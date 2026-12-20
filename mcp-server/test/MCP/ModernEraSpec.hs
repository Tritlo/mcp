{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module:      MCP.ModernEraSpec
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

The stateless protocol revision @2026-07-28@ (the modern era), served next
to @2025-06-18@: both HTTP transports and stdio.
-}
module MCP.ModernEraSpec (modernEraSpec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, throwIO, try)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad (forM_)
import Data.Aeson (Value, encode, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Pair)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.IntMap qualified as IM
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import MCP.HTTPConformance (
    Transport (..),
    authTransport,
    awaitPending,
    send,
    simpleTransport,
    sseMessages,
    statusOf,
 )
import MCP.Server
import MCP.Server.HTTP.Internal
import MCP.Server.Modern
import MCP.StdioIntegration (sendMsg, withStdioServerState)
import MCP.TestServer (TestUser (..), createTestAppWithJWT, initializeTestState)
import MCP.TestUtils (
    createCallToolRequest,
    createInitializeRequest,
    createListToolsRequest,
    createReadResourceRequest,
    createSetLevelRequest,
 )
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Application)
import Network.Wai.Test (SResponse (..))
import Servant.Auth.Server qualified as AuthServer
import System.IO (Handle)
import System.Timeout (timeout)
import Test.Hspec

modernEraSpec :: Spec
modernEraSpec = describe "Protocol revision 2026-07-28 (modern era)" $ do
    unitSpec
    forM_ [authTransport, simpleTransport] httpSpec
    authenticationSpec
    interleavingSpec
    legacyVersionHeaderSpec
    listenSpec
    stdioSpec
    errorDataLeakSpec

-- ---------------------------------------------------------------------------
-- Server under test
-- ---------------------------------------------------------------------------

expectedServerInfo :: Value
expectedServerInfo = object ["name" .= ("modern-server" :: Text), "version" .= ("2.0.0" :: Text)]

serverCaps :: ServerCapabilities
serverCaps =
    ServerCapabilities
        { logging = Nothing
        , prompts = Nothing
        , resources = Just (ResourcesCapability Nothing Nothing)
        , tools = Just (ToolsCapability (Just True))
        , completions = Nothing
        , experimental = Nothing
        , extensions = Just (Map.fromList [("io.modelcontextprotocol/skills", object [])])
        }

modernTools :: [ToolHandler]
modernTools =
    [ toolHandler
        "echo"
        (Just "Echoes its message")
        ( InputSchema
            "object"
            (Just (Map.fromList [("message", object ["type" .= ("string" :: Text)])]))
            (Just ["message"])
        )
        $ \args -> pure $ ProcessSuccess $ toolTextResult [maybe "" textOf (args >>= Map.lookup "message")]
    , (toolHandler "meta-tool" (Just "Sets _meta everywhere") emptySchema metaResult)
        { tool_meta = Just (Metadata (Map.fromList [("com.example/ui", "panel")]))
        }
    , toolHandler "ask-tool" (Just "Asks the client") emptySchema $ \_ ->
        pure $
            ProcessClientInput "elicitation/create" (object ["message" .= ("name?" :: Text)]) $
                \_ -> pure $ ProcessSuccess $ toolTextResult ["continued"]
    , toolHandler "context-tool" (Just "Reports the request context") emptySchema $ \_ -> do
        ctx <- getRequestContext
        pure $ ProcessSuccess $ (toolTextResult ["context"]){structuredContent = Just (contextMap ctx)}
    , toolHandler "sampling-tool" (Just "Needs sampling") emptySchema $ \_ ->
        requireClientCapabilities (object ["sampling" .= object []]) $
            pure (ProcessSuccess (toolTextResult ["sampled"]))
    , toolHandler "legacy-code-tool" (Just "Fails with -32002") emptySchema $ \_ ->
        pure (ProcessRPCError (-32002) "Gone")
    , toolHandler "url-elicitation-tool" (Just "Fails with -32042") emptySchema $ \_ ->
        pure (ProcessRPCError (-32042) "Open a URL first")
    , toolHandler "region-tool" (Just "Mirrors parameters into headers") regionSchema $ \_ ->
        pure (ProcessSuccess (toolTextResult ["routed"]))
    , toolHandler "stale-data-tool" (Just "Sets error data, then fails differently") emptySchema $ \_ -> do
        _ <- resourceNotFound "res://gone"
        pure (ProcessRPCError iNVALID_PARAMS "Something else")
    ]
  where
    emptySchema = InputSchema "object" Nothing Nothing
    textOf = \case
        Aeson.String t -> t
        _ -> ""
    metaResult _ =
        pure $
            ProcessSuccess $
                CallToolResult
                    { content =
                        [ TextBlock $
                            TextContent "text" "with meta" Nothing (Just (Metadata (Map.fromList [("com.example/hint", "x")])))
                        ]
                    , structuredContent = Nothing
                    , isError = Nothing
                    , _meta = Just (Metadata (Map.fromList [("com.example/trace", "abc")]))
                    }

-- | The Tool a handler publishes (before sanitizing).
toolOf :: ToolHandler -> Tool
toolOf ToolHandler{..} =
    Tool
        { name = tool_name
        , title = tool_title
        , description = tool_description
        , inputSchema = tool_input
        , outputSchema = tool_output
        , annotations = tool_annotations
        , _meta = tool_meta
        }

-- | 'regionSchema' without the unreachable annotation.
regionValid :: InputSchema
regionValid = sanitizeHeaderAnnotations regionSchema

-- | Parameters marked with x-mcp-header, one of them nested, one unreachable.
regionSchema :: InputSchema
regionSchema =
    InputSchema
        "object"
        ( Just $
            Map.fromList
                [ ("region", object ["type" .= ("string" :: Text), "x-mcp-header" .= ("Region" :: Text)])
                , ("count", object ["type" .= ("integer" :: Text), "x-mcp-header" .= ("Count" :: Text)])
                , ("dry", object ["type" .= ("boolean" :: Text), "x-mcp-header" .= ("Dry-Run" :: Text)])
                ,
                    ( "opts"
                    , object
                        [ "type" .= ("object" :: Text)
                        , "properties" .= object ["zone" .= object ["type" .= ("string" :: Text), "x-mcp-header" .= ("Zone" :: Text)]]
                        ]
                    )
                ,
                    ( "list"
                    , object
                        [ "type" .= ("array" :: Text)
                        , "items" .= object ["type" .= ("string" :: Text), "x-mcp-header" .= ("Item" :: Text)]
                        ]
                    )
                ]
        )
        (Just ["region"])

-- | 'regionSchema' as published: the unreachable annotation under @items@ removed.
regionSchemaPublished :: Value
regionSchemaPublished = case toJSON regionSchema of
    Aeson.Object o
        | Just (Aeson.Object ps) <- KM.lookup "properties" o ->
            Aeson.Object $
                KM.insert
                    "properties"
                    ( Aeson.Object $
                        KM.insert
                            "list"
                            (object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]])
                            ps
                    )
                    o
    v -> v

-- | A tool with one valid and several invalid x-mcp-header annotations.
badHeaderTool :: ToolHandler
badHeaderTool =
    toolHandler "bad-header-tool" (Just "Invalid annotations") schema $ \_ ->
        pure (ProcessSuccess (toolTextResult ["called"]))
  where
    prop ty h = object ["type" .= (ty :: Text), "x-mcp-header" .= (h :: Text)]
    schema =
        InputSchema
            "object"
            ( Just $
                Map.fromList
                    [ ("spaced", prop "string" "Bad Name")
                    , ("empty", prop "string" "")
                    , ("num", prop "number" "Num")
                    , ("arr", prop "array" "Arr")
                    , ("obj", prop "object" "Obj")
                    , ("d1", prop "string" "Dup")
                    , ("d2", prop "string" "dup")
                    , ("deep", object ["type" .= ("array" :: Text), "items" .= prop "string" "Item"])
                    , ("ok", prop "string" "Ok")
                    ]
            )
            Nothing

-- | The request context as JSON, for the context tool.
contextMap :: Maybe RequestContext -> Map.Map Text Value
contextMap Nothing = Map.fromList [("context", Aeson.Null)]
contextMap (Just RequestContext{..}) =
    Map.fromList
        [ ("era", toJSON (show request_era))
        , ("protocolVersion", toJSON request_protocol_version)
        , ("capabilities", toJSON request_client_capabilities)
        , ("capabilitiesRaw", toJSON request_client_capabilities_raw)
        , ("logLevel", toJSON request_log_level)
        , ("mcpMethodHeader", toJSON (decodeUtf8 <$> (request_http_headers >>= lookup "Mcp-Method")))
        , ("hasHeaders", toJSON (request_http_headers /= Nothing))
        ]

modernHandlers :: ProcessHandlers
modernHandlers =
    withToolHandlers modernTools $
        defaultProcessHandlers
            { listResourcesHandler = Just $ \_ ->
                pure $
                    ProcessSuccess $
                        ListResourcesResult
                            [Resource "res://known" "known" Nothing Nothing Nothing Nothing Nothing Nothing]
                            Nothing
                            Nothing
            , readResourceHandler = Just $ \(ReadResourceParams u) -> case u of
                "res://known" ->
                    pure $
                        ProcessSuccess $
                            ReadResourceResult [TextResource (TextResourceContents u "known" Nothing Nothing)] Nothing
                _ -> resourceNotFound u
            , fallbackHandler = Just fallback
            }
  where
    fallback mthd _params = case mthd of
        "skills/list" -> fmap Just $
            requireClientCapabilities (object ["extensions" .= object ["io.modelcontextprotocol/skills" .= object []]]) $ do
                ctx <- getRequestContext
                let settings = do
                        RequestContext{request_client_capabilities = Just ClientCapabilities{extensions = Just exts}} <- ctx
                        Map.lookup "io.modelcontextprotocol/skills" exts
                pure $
                    ProcessSuccess $
                        object
                            [ "skills" .= [object ["name" .= ("haskell" :: Text)]]
                            , "clientSettings" .= settings
                            , "ttlMs" .= (60000 :: Int)
                            , "cacheScope" .= ("public" :: Text)
                            ]
        "custom/null" -> pure (Just (ProcessSuccess Aeson.Null))
        "custom/array" -> pure (Just (ProcessSuccess (toJSON [1 :: Int, 2])))
        "declines/after-check" -> do
            _ <- requireClientCapabilities (object ["sampling" .= object []]) (pure (ProcessSuccess Aeson.Null))
            pure Nothing
        "tasks/get" ->
            pure $ Just $ ProcessSuccess $ object ["resultType" .= ("task" :: Text), "taskId" .= ("t1" :: Text)]
        "custom/own-meta" ->
            pure $
                Just $
                    ProcessSuccess $
                        object
                            [ "_meta"
                                .= object ["io.modelcontextprotocol/serverInfo" .= object ["name" .= ("other" :: Text), "version" .= ("9" :: Text)]]
                            ]
        _ -> pure Nothing

-- | Counts how often the handler-init hook ran.
newModernState :: IO (MVar MCPServerState, IORef Int)
newModernState = do
    init_calls <- newIORef 0
    st <-
        newMVar $
            initMCPServerState
                initializeTestState
                (Just (\_ h -> modifyIORef init_calls (+ 1) >> pure h))
                Nothing
                serverCaps
                (Implementation "modern-server" "2.0.0" Nothing)
                (Just "Use the tools.")
                modernHandlers
    pure (st, init_calls)

data Env = Env
    { env_app :: Application
    , env_auth :: [HTTP.Header]
    , env_state :: MVar MCPServerState
    , env_init_calls :: IORef Int
    }

withModern :: Transport -> (Env -> IO a) -> IO a
withModern t k = do
    (st, calls) <- newModernState
    (app, auth) <- transport_app t st
    k (Env app auth st calls)

-- ---------------------------------------------------------------------------
-- Request helpers
-- ---------------------------------------------------------------------------

-- | The _meta of a modern request with the given client capabilities.
metaWith :: Value -> Value
metaWith caps =
    object
        [ "io.modelcontextprotocol/protocolVersion" .= ("2026-07-28" :: Text)
        , "io.modelcontextprotocol/clientCapabilities" .= caps
        , "io.modelcontextprotocol/clientInfo" .= object ["name" .= ("spec" :: Text), "version" .= ("1" :: Text)]
        ]

-- | A modern request with the given params members (and default _meta).
modernReq :: Int -> Text -> [Pair] -> Value
modernReq i m ps = modernReqMeta i m ps (metaWith (object []))

modernReqMeta :: Int -> Text -> [Pair] -> Value -> Value
modernReqMeta i m ps meta = rawReq i m (object (("_meta" .= meta) : ps))

rawReq :: Int -> Text -> Value -> Value
rawReq i m params = object ["jsonrpc" .= ("2.0" :: Text), "id" .= i, "method" .= m, "params" .= params]

-- | The headers of a modern request: version, method and (maybe) name.
modernHeaders :: Text -> Maybe BS.ByteString -> [HTTP.Header]
modernHeaders m name =
    [ ("Content-Type", "application/json")
    , ("Accept", "application/json, text/event-stream")
    , ("MCP-Protocol-Version", "2026-07-28")
    , ("Mcp-Method", BSC.pack (T.unpack m))
    ]
        <> maybe [] (\n -> [("Mcp-Name", n)]) name

postWith :: Env -> [HTTP.Header] -> Value -> IO SResponse
postWith Env{..} hdrs v = send env_app HTTP.methodPost "/mcp" (hdrs <> env_auth) (encode v)

-- | POST a modern request with matching headers.
postModern :: Env -> Value -> IO SResponse
postModern env v = postWith env (modernHeaders (methodOf v) (nameHeader v)) v
  where
    methodOf (Aeson.Object o) | Just (Aeson.String m) <- KM.lookup "method" o = m
    methodOf _ = ""
    nameHeader (Aeson.Object o)
        | Just (Aeson.Object p) <- KM.lookup "params" o =
            case (KM.lookup "name" p, KM.lookup "uri" p) of
                (Just (Aeson.String n), _) -> Just (BSC.pack (T.unpack n))
                (_, Just (Aeson.String u)) -> Just (BSC.pack (T.unpack u))
                _ -> Nothing
    nameHeader _ = Nothing

bodyJSON :: SResponse -> IO Value
bodyJSON resp = case Aeson.eitherDecode (simpleBody resp) of
    Right v -> pure v
    Left err -> fail ("expected a JSON body: " <> err <> ", got " <> show (simpleBody resp))

contentType :: SResponse -> Maybe BS.ByteString
contentType = lookup "Content-Type" . simpleHeaders

-- | Expect a JSON-RPC result with the given status; return the result.
expectResult :: SResponse -> IO Value
expectResult resp = do
    statusOf resp `shouldBe` 200
    contentType resp `shouldBe` Just "application/json"
    v <- bodyJSON resp
    case v of
        Aeson.Object o | Just r <- KM.lookup "result" o -> pure r
        _ -> fail ("expected a result, got " <> show v)

-- | Expect a JSON-RPC error with the given status and id; return code and object.
expectError :: Int -> Value -> SResponse -> IO (Int, Aeson.Object)
expectError status rid resp = do
    statusOf resp `shouldBe` status
    contentType resp `shouldBe` Just "application/json"
    v <- bodyJSON resp
    case v of
        Aeson.Object o
            | Just (Aeson.Object e) <- KM.lookup "error" o
            , Just (Aeson.Number c) <- KM.lookup "code" e -> do
                KM.lookup "id" o `shouldBe` Just rid
                pure (round c, e)
        _ -> fail ("expected an error, got " <> show v)

errorCodeOf :: Int -> Value -> SResponse -> IO Int
errorCodeOf status rid resp = fst <$> expectError status rid resp

field :: Text -> Value -> Maybe Value
field k (Aeson.Object o) = KM.lookup (Key.fromText k) o
field _ _ = Nothing

num :: Int -> Value
num = toJSON

-- ---------------------------------------------------------------------------
-- Unit tests
-- ---------------------------------------------------------------------------

unitSpec :: Spec
unitSpec = describe "classification and header values" $ do
    it "classifies by _meta protocol version or server/discover" $ do
        requestEra "tools/list" (object ["_meta" .= metaWith (object [])]) `shouldBe` ModernEra
        requestEra "tools/list" (object ["_meta" .= object ["io.modelcontextprotocol/protocolVersion" .= (1 :: Int)]])
            `shouldBe` ModernEra
        requestEra "server/discover" Aeson.Null `shouldBe` ModernEra
        requestEra "tools/list" (object []) `shouldBe` LegacyEra
        requestEra "initialize" (toJSON (object ["protocolVersion" .= ("2025-06-18" :: Text)])) `shouldBe` LegacyEra
        requestEra "tools/call" (object ["_meta" .= object ["progressToken" .= (1 :: Int)]]) `shouldBe` LegacyEra

    it "decodes header values" $ do
        decodeHeaderValue True "  echo\t" `shouldBe` Right "echo"
        decodeHeaderValue True "=?base64?SGVsbG8sIOS4lueVjA==?=" `shouldBe` Right "Hello, \19990\30028"
        decodeHeaderValue False "=?base64?ZWNobw==?=" `shouldBe` Right "=?base64?ZWNobw==?="
        decodeHeaderValue True "=?base64?ZWNobw==" `shouldBe` Right "=?base64?ZWNobw=="
        decodeHeaderValue True "=?base64?SGVsbG8?=" `shouldSatisfy` isLeft
        decodeHeaderValue True "=?base64?SGVs!!!bG8=?=" `shouldSatisfy` isLeft
        decodeHeaderValue True "ec\nho" `shouldSatisfy` isLeft
        decodeHeaderValue True "\195\169cho" `shouldSatisfy` isLeft

    it "keeps handler-set result fields and adds the missing ones" $ do
        (st, _) <- newModernState
        s <- readMVar st
        let complete = object ["resultType" .= ("complete" :: Text)]
        modernResultValue s "tools/list" (object ["ttlMs" .= (5 :: Int), "cacheScope" .= ("public" :: Text)])
            `shouldBe` object
                [ "ttlMs" .= (5 :: Int)
                , "cacheScope" .= ("public" :: Text)
                , "resultType" .= ("complete" :: Text)
                , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                ]
        modernResultValue s "tools/list" (object ["resultType" .= ("input_required" :: Text)])
            `shouldBe` object
                [ "resultType" .= ("input_required" :: Text)
                , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                ]
        field "ttlMs" (modernResultValue s "tools/call" complete) `shouldBe` Nothing
        modernResultValue s "x" Aeson.Null
            `shouldBe` object
                [ "resultType" .= ("complete" :: Text)
                , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                ]

    it "redacts credentials when a modern context is shown" $ do
        let meta = RequestMeta "2026-07-28" (object []) Nothing Nothing
            ctx = modernRequestContext meta (Just [("Authorization", "Bearer secret-token"), ("Mcp-Method", "tools/list")])
        show ctx `shouldNotSatisfy` T.isInfixOf "secret-token" . T.pack
        show ctx `shouldSatisfy` T.isInfixOf "tools/list" . T.pack

    it "maps error codes the revision forbids" $ do
        let code (JSONRPCErrorInfo c _ _) = c
        code (modernErrorInfo (JSONRPCErrorInfo (-32002) "m" Nothing)) `shouldBe` iNVALID_PARAMS
        code (modernErrorInfo (JSONRPCErrorInfo (-32042) "m" Nothing)) `shouldBe` iNTERNAL_ERROR
        code (modernErrorInfo (JSONRPCErrorInfo (-32050) "m" Nothing)) `shouldBe` iNTERNAL_ERROR
        code (modernErrorInfo (JSONRPCErrorInfo (-32021) "m" Nothing)) `shouldBe` -32021
        code (modernErrorInfo (JSONRPCErrorInfo (-32010) "m" Nothing)) `shouldBe` -32010
        code (modernErrorInfo (JSONRPCErrorInfo 404 "m" Nothing)) `shouldBe` 404
  where
    isLeft = either (const True) (const False)

-- ---------------------------------------------------------------------------
-- Both HTTP transports
-- ---------------------------------------------------------------------------

httpSpec :: Transport -> Spec
httpSpec t = describe (transport_name t) $ around (withModern t) $ do
    describe "server/discover" $ do
        it "answers with versions, capabilities, instructions, caching hints and server info" $ \env -> do
            resp <- postModern env (modernReq 1 "server/discover" [])
            statusOf resp `shouldBe` 200
            contentType resp `shouldBe` Just "application/json"
            bodyJSON resp
                `shouldReturn` object
                    [ "jsonrpc" .= ("2.0" :: Text)
                    , "id" .= (1 :: Int)
                    , "result"
                        .= object
                            [ "supportedVersions" .= ["2026-07-28", "2025-06-18" :: Text]
                            , "capabilities"
                                .= object
                                    [ "resources" .= object []
                                    , "tools" .= object ["listChanged" .= True]
                                    , "extensions" .= object ["io.modelcontextprotocol/skills" .= object []]
                                    ]
                            , "instructions" .= ("Use the tools." :: Text)
                            , "resultType" .= ("complete" :: Text)
                            , "ttlMs" .= (0 :: Int)
                            , "cacheScope" .= ("private" :: Text)
                            , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                            ]
                    ]

        it "uses the configured caching hints, per method" $ \env -> do
            let policy m
                    | m == "resources/read" = CachePolicy 1000 CachePrivate
                    | m == "server/discover" = CachePolicy (-5) CachePublic
                    | otherwise = CachePolicy 300000 CachePublic
            modifyMVar_ (env_state env) $ \s -> pure s{mcp_cache_policy = policy}
            res <- expectResult =<< postModern env (modernReq 1 "server/discover" [])
            field "ttlMs" res `shouldBe` Just (num 0)
            field "cacheScope" res `shouldBe` Just "public"
            list <- expectResult =<< postModern env (modernReq 2 "resources/list" [])
            field "ttlMs" list `shouldBe` Just (num 300000)
            field "cacheScope" list `shouldBe` Just "public"
            rd <- expectResult =<< postModern env (modernReq 3 "resources/read" ["uri" .= ("res://known" :: Text)])
            field "ttlMs" rd `shouldBe` Just (num 1000)
            field "cacheScope" rd `shouldBe` Just "private"
            call <- expectResult =<< postModern env (modernReq 4 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]])
            field "ttlMs" call `shouldBe` Nothing

        it "does not need clientInfo" $ \env -> do
            let meta =
                    object
                        [ "io.modelcontextprotocol/protocolVersion" .= ("2026-07-28" :: Text)
                        , "io.modelcontextprotocol/clientCapabilities" .= object []
                        ]
            _ <- expectResult =<< postModern env (modernReqMeta 1 "server/discover" [] meta)
            pure ()

    describe "tools" $ do
        it "lists the tools with exact JSON" $ \env -> do
            resp <- postModern env (modernReq 2 "tools/list" [])
            res <- expectResult resp
            let schema = object ["type" .= ("object" :: Text)]
                tool n d extra = object (["name" .= (n :: Text), "description" .= (d :: Text), "inputSchema" .= schema] <> extra)
            res
                `shouldBe` object
                    [ "tools"
                        .= [ object
                                [ "name" .= ("echo" :: Text)
                                , "description" .= ("Echoes its message" :: Text)
                                , "inputSchema"
                                    .= object
                                        [ "type" .= ("object" :: Text)
                                        , "properties" .= object ["message" .= object ["type" .= ("string" :: Text)]]
                                        , "required" .= ["message" :: Text]
                                        ]
                                ]
                           , tool "meta-tool" "Sets _meta everywhere" ["_meta" .= object ["com.example/ui" .= ("panel" :: Text)]]
                           , tool "ask-tool" "Asks the client" []
                           , tool "context-tool" "Reports the request context" []
                           , tool "sampling-tool" "Needs sampling" []
                           , tool "legacy-code-tool" "Fails with -32002" []
                           , tool "url-elicitation-tool" "Fails with -32042" []
                           , object
                                [ "name" .= ("region-tool" :: Text)
                                , "description" .= ("Mirrors parameters into headers" :: Text)
                                , "inputSchema" .= regionSchemaPublished
                                ]
                           , tool "stale-data-tool" "Sets error data, then fails differently" []
                           ]
                    , "resultType" .= ("complete" :: Text)
                    , "ttlMs" .= (0 :: Int)
                    , "cacheScope" .= ("private" :: Text)
                    , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                    ]

        it "lists the tools in the same order every time" $ \env -> do
            a <- expectResult =<< postModern env (modernReq 1 "tools/list" [])
            b <- expectResult =<< postModern env (modernReq 2 "tools/list" [])
            field "tools" a `shouldBe` field "tools" b

        it "calls a tool with exact JSON" $ \env -> do
            resp <- postModern env (modernReq 3 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("hi" :: Text)]])
            statusOf resp `shouldBe` 200
            bodyJSON resp
                `shouldReturn` object
                    [ "jsonrpc" .= ("2.0" :: Text)
                    , "id" .= (3 :: Int)
                    , "result"
                        .= object
                            [ "content" .= [object ["type" .= ("text" :: Text), "text" .= ("hi" :: Text)]]
                            , "isError" .= False
                            , "resultType" .= ("complete" :: Text)
                            , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                            ]
                    ]

        it "answers an unknown tool with -32602" $ \env -> do
            resp <- postModern env (modernReq 4 "tools/call" ["name" .= ("nope" :: Text)])
            errorCodeOf 200 (num 4) resp `shouldReturn` iNVALID_PARAMS

        it "reports a missing required argument as an isError result" $ \env -> do
            res <- expectResult =<< postModern env (modernReq 5 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object []])
            field "isError" res `shouldBe` Just (Aeson.Bool True)
            field "content" res
                `shouldBe` Just (toJSON [object ["type" .= ("text" :: Text), "text" .= ("Missing required arguments: message" :: Text)]])
            res2 <- expectResult =<< postModern env (modernReq 6 "tools/call" ["name" .= ("echo" :: Text)])
            field "isError" res2 `shouldBe` Just (Aeson.Bool True)

        it "sends _meta as _meta, next to the server info" $ \env -> do
            res <- expectResult =<< postModern env (modernReq 7 "tools/call" ["name" .= ("meta-tool" :: Text)])
            res
                `shouldBe` object
                    [ "content"
                        .= [ object
                                [ "type" .= ("text" :: Text)
                                , "text" .= ("with meta" :: Text)
                                , "_meta" .= object ["com.example/hint" .= ("x" :: Text)]
                                ]
                           ]
                    , "resultType" .= ("complete" :: Text)
                    , "_meta"
                        .= object
                            [ "com.example/trace" .= ("abc" :: Text)
                            , "io.modelcontextprotocol/serverInfo" .= expectedServerInfo
                            ]
                    ]

        it "maps -32002 to -32602 and -32042 to -32603" $ \env -> do
            r1 <- postModern env (modernReq 8 "tools/call" ["name" .= ("legacy-code-tool" :: Text)])
            errorCodeOf 200 (num 8) r1 `shouldReturn` iNVALID_PARAMS
            r2 <- postModern env (modernReq 9 "tools/call" ["name" .= ("url-elicitation-tool" :: Text)])
            errorCodeOf 200 (num 9) r2 `shouldReturn` iNTERNAL_ERROR

    describe "resources" $ do
        it "answers a missing resource with -32602 and the URI" $ \env -> do
            resp <- postModern env (modernReq 10 "resources/read" ["uri" .= ("res://missing" :: Text)])
            (code, e) <- expectError 200 (num 10) resp
            code `shouldBe` iNVALID_PARAMS
            KM.lookup "data" e `shouldBe` Just (object ["uri" .= ("res://missing" :: Text)])

        it "adds caching hints to resources/read" $ \env -> do
            res <- expectResult =<< postModern env (modernReq 11 "resources/read" ["uri" .= ("res://known" :: Text)])
            field "ttlMs" res `shouldBe` Just (num 0)
            field "cacheScope" res `shouldBe` Just "private"

    describe "header validation" $ do
        let call_req = modernReq 20 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]]
            base = filter ((`notElem` ["MCP-Protocol-Version", "Mcp-Method", "Mcp-Name"]) . fst) (modernHeaders "tools/call" Nothing)
            mismatch env hdrs v = do
                resp <- postWith env hdrs v
                errorCodeOf 400 (fromMaybe Aeson.Null (field "id" v)) resp `shouldReturn` hEADER_MISMATCH
            accept env hdrs v = do
                _ <- expectResult =<< postWith env hdrs v
                pure ()
        it "rejects a missing MCP-Protocol-Version" $ \env ->
            mismatch env (base <> [("Mcp-Method", "tools/call"), ("Mcp-Name", "echo")]) call_req
        it "rejects an MCP-Protocol-Version that differs from _meta" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2025-06-18"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "echo")]) call_req
        it "rejects a missing Mcp-Method" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Name", "echo")]) call_req
        it "rejects a mismatched Mcp-Method" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/list"), ("Mcp-Name", "echo")]) call_req
        it "compares values case-sensitively" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "TOOLS/CALL"), ("Mcp-Name", "echo")]) call_req
        it "rejects a missing Mcp-Name on tools/call" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call")]) call_req
        it "rejects a mismatched Mcp-Name on tools/call" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "add")]) call_req
        it "rejects a missing or mismatched Mcp-Name on resources/read and prompts/get" $ \env -> do
            let read_req = modernReq 21 "resources/read" ["uri" .= ("res://known" :: Text)]
                prompt_req = modernReq 22 "prompts/get" ["name" .= ("p" :: Text)]
            mismatch env (modernHeaders "resources/read" Nothing) read_req
            mismatch env (modernHeaders "resources/read" (Just "res://other")) read_req
            mismatch env (modernHeaders "prompts/get" Nothing) prompt_req
            mismatch env (modernHeaders "prompts/get" (Just "q")) prompt_req
        it "accepts the resource URI as Mcp-Name" $ \env ->
            accept env (modernHeaders "resources/read" (Just "res://known")) (modernReq 21 "resources/read" ["uri" .= ("res://known" :: Text)])
        it "accepts header names in any case" $ \env ->
            accept
                env
                (base <> [("mcp-protocol-version", "2026-07-28"), ("MCP-METHOD", "tools/call"), ("mcp-name", "echo")])
                call_req
        it "accepts whitespace around header values" $ \env ->
            accept env (base <> [("MCP-Protocol-Version", " 2026-07-28 "), ("Mcp-Method", "\ttools/call "), ("Mcp-Name", "  echo  ")]) call_req
        it "decodes a Base64 Mcp-Name before comparing" $ \env ->
            accept env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "=?base64?ZWNobw==?=")]) call_req
        it "rejects a Base64 Mcp-Name that decodes to another name" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "=?base64?YWRk?=")]) call_req
        it "rejects invalid Base64 in Mcp-Name" $ \env -> do
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "=?base64?ZWNobw?=")]) call_req
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "=?base64?ZW!obw==?=")]) call_req
        it "decodes a Base64 name that is not ASCII" $ \env -> do
            let req = modernReq 23 "tools/call" ["name" .= ("h\233llo" :: Text)]
            resp <- postWith env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "=?base64?aMOpbGxv?=")]) req
            -- The headers match; the tool does not exist.
            errorCodeOf 200 (num 23) resp `shouldReturn` iNVALID_PARAMS
        it "rejects a header value with invalid characters" $ \env ->
            mismatch env (base <> [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call"), ("Mcp-Name", "ech\255")]) call_req
        it "ignores Mcp-Param headers" $ \env ->
            accept env (modernHeaders "tools/call" (Just "echo") <> [("Mcp-Param-Region", "\255")]) call_req
        it "validates _meta before the headers" $ \env -> do
            let req = modernReqMeta 24 "tools/list" [] (object ["io.modelcontextprotocol/clientCapabilities" .= object []])
            -- The version header makes it modern; the body lacks the version
            -- the header would be compared with: -32602, not -32020.
            resp <- postWith env (modernHeaders "tools/list" Nothing) req
            errorCodeOf 400 (num 24) resp `shouldReturn` iNVALID_PARAMS
        it "checks the headers before the protocol version" $ \env -> do
            let meta = object ["io.modelcontextprotocol/protocolVersion" .= ("2099-01-01" :: Text), "io.modelcontextprotocol/clientCapabilities" .= object []]
                req = modernReqMeta 25 "tools/list" [] meta
            resp <- postWith env (modernHeaders "tools/list" Nothing) req
            errorCodeOf 400 (num 25) resp `shouldReturn` hEADER_MISMATCH

    describe "Mcp-Param headers (x-mcp-header)" $ do
        let call i args = modernReq i "tools/call" ["name" .= ("region-tool" :: Text), "arguments" .= object args]
            hdrs extra = modernHeaders "tools/call" (Just "region-tool") <> extra
            ok env extra args = do
                res <- expectResult =<< postWith env (hdrs extra) (call 40 args)
                field "isError" res `shouldBe` Just (Aeson.Bool False)
            bad env extra args = do
                resp <- postWith env (hdrs extra) (call 41 args)
                errorCodeOf 400 (num 41) resp `shouldReturn` hEADER_MISMATCH
            region = ["region" .= ("us-west1" :: Text)]
        it "accepts matching headers" $ \env ->
            ok
                env
                [("Mcp-Param-Region", "us-west1"), ("mcp-param-count", "42.0"), ("Mcp-Param-Dry-Run", "true"), ("Mcp-Param-Zone", "a")]
                (region <> ["count" .= (42 :: Int), "dry" .= True, "opts" .= object ["zone" .= ("a" :: Text)]])
        it "decodes a Base64 value" $ \env ->
            ok env [("Mcp-Param-Region", "=?base64?dXMtd2VzdDE=?=")] region
        it "rejects a mismatching value" $ \env ->
            bad env [("Mcp-Param-Region", "eu-west1")] region
        it "rejects a missing header when the argument is present" $ \env ->
            bad env [] region
        it "rejects a header without the argument" $ \env ->
            bad env [("Mcp-Param-Region", "us-west1"), ("Mcp-Param-Count", "1")] region
        it "does not expect a header for a null argument" $ \env ->
            ok env [("Mcp-Param-Region", "us-west1")] (region <> ["count" .= Aeson.Null])
        it "compares integers numerically and booleans literally" $ \env -> do
            bad env [("Mcp-Param-Region", "us-west1"), ("Mcp-Param-Count", "43")] (region <> ["count" .= (42 :: Int)])
            bad env [("Mcp-Param-Region", "us-west1"), ("Mcp-Param-Dry-Run", "True")] (region <> ["dry" .= True])
        it "rejects invalid Base64 and invalid characters" $ \env -> do
            bad env [("Mcp-Param-Region", "=?base64?dXMtd2VzdDE?=")] region
            bad env [("Mcp-Param-Region", "us-west\255")] region
        it "rejects a header repeated with different values" $ \env ->
            bad env [("Mcp-Param-Region", "us-west1"), ("Mcp-Param-Region", "eu-west1")] region
        it "checks nested properties and ignores unreachable annotations" $ \env -> do
            bad env [("Mcp-Param-Region", "us-west1")] (region <> ["opts" .= object ["zone" .= ("a" :: Text)]])
            ok env [("Mcp-Param-Region", "us-west1")] (region <> ["list" .= ["x" :: Text]])
        it "leaves legacy requests alone" $ \env -> do
            let legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream"), ("Mcp-Param-Region", "nowhere")]
            resp <- postWith env legacy_hdrs (toJSON (createCallToolRequest 42 "region-tool" [("region", "us-west1")]))
            statusOf resp `shouldBe` 200

    describe "invalid x-mcp-header annotations" $ do
        it "lists every invalid annotation" $ \_ -> do
            let problems = headerAnnotationProblems [toolOf badHeaderTool]
            length problems `shouldBe` 8
            forM_ ["'Bad Name'", "'' of", "type number", "type array", "type object", "'Dup'", "'dup'", "deep.items"] $ \needle ->
                (needle, any (needle `T.isInfixOf`) problems) `shouldBe` (needle, True)
            headerAnnotationProblems [toolOf (toolHandler "fine" Nothing regionValid (const (pure (ProcessSuccess (toolTextResult [])))))] `shouldBe` []
        it "does not let an otherwise invalid annotation collide with a valid one" $ \_ -> do
            let schema =
                    InputSchema
                        "object"
                        ( Just $
                            Map.fromList
                                [ ("good", object ["type" .= ("string" :: Text), "x-mcp-header" .= ("Dup" :: Text)])
                                , ("blob", object ["type" .= ("object" :: Text), "x-mcp-header" .= ("dup" :: Text)])
                                ]
                        )
                        Nothing
                problems = schemaHeaderAnnotationProblems schema
            length problems `shouldBe` 1
            any ("type object" `T.isInfixOf`) problems `shouldBe` True
            case properties (sanitizeHeaderAnnotations schema) >>= Map.lookup "good" of
                Just (Aeson.Object o) -> KM.lookup "x-mcp-header" o `shouldBe` Just "Dup"
                other -> expectationFailure ("expected the good property, got " <> show other)
        it "publishes only the valid annotations and enforces only those" $ \_ -> do
            st <- newMVar $
                initMCPServerState
                    initializeTestState
                    Nothing
                    Nothing
                    (ServerCapabilities Nothing Nothing Nothing (Just (ToolsCapability Nothing)) Nothing Nothing Nothing)
                    (Implementation "bad" "1" Nothing)
                    Nothing
                    (withToolHandlers [badHeaderTool] defaultProcessHandlers)
            (app, auth) <- transport_app simpleTransport st
            calls <- newIORef 0
            let env = Env app auth st calls
            list <- expectResult =<< postModern env (modernReq 1 "tools/list" [])
            let published = field "tools" list
                annotations = case published of
                    Just (Aeson.Array ts) -> [h | Aeson.Object tl <- foldr (:) [] ts, Just (Aeson.Object sch) <- [KM.lookup "inputSchema" tl], Just (Aeson.Object ps) <- [KM.lookup "properties" sch], (_, Aeson.Object p) <- KM.toList ps, Just h <- [KM.lookup "x-mcp-header" p]]
                    _ -> []
            annotations `shouldBe` ["Ok"]
            let first_tool = published >>= \case
                    Aeson.Array ts -> foldr (const . Just) Nothing ts
                    _ -> Nothing
            (first_tool >>= field "inputSchema" >>= field "properties" >>= field "deep" >>= field "items")
                `shouldBe` Just (object ["type" .= ("string" :: Text)])
            let args = ["spaced" .= ("a" :: Text), "num" .= (1 :: Int), "d1" .= ("x" :: Text), "d2" .= ("y" :: Text), "ok" .= ("v" :: Text)]
                call i = modernReq i "tools/call" ["name" .= ("bad-header-tool" :: Text), "arguments" .= object args]
            res <- expectResult =<< postWith env (modernHeaders "tools/call" (Just "bad-header-tool") <> [("Mcp-Param-Ok", "v")]) (call 2)
            field "isError" res `shouldBe` Just (Aeson.Bool False)
            resp <- postWith env (modernHeaders "tools/call" (Just "bad-header-tool")) (call 3)
            errorCodeOf 400 (num 3) resp `shouldReturn` hEADER_MISMATCH

    describe "errors whose id cannot be read" $ do
        let raw env hdrs body = send (env_app env) HTTP.methodPost "/mcp" (hdrs <> env_auth env) body
            noId resp = do
                statusOf resp `shouldBe` 400
                v <- bodyJSON resp
                field "id" v `shouldBe` Nothing
                (field "error" v >>= field "code") `shouldSatisfy` (/= Nothing)
            nullId resp = do
                statusOf resp `shouldBe` 400
                v <- bodyJSON resp
                field "id" v `shouldBe` Just Aeson.Null
            bodies =
                [ "{"
                , "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}]"
                , "{\"jsonrpc\":\"2.0\",\"id\":1}"
                , "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"
                , "{\"jsonrpc\":\"2.0\",\"id\":{\"a\":1},\"method\":\"tools/list\"}"
                ]
            legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
        it "has no id when the request is modern by its header" $ \env ->
            forM_ bodies $ \b -> raw env (modernHeaders "tools/list" Nothing) b >>= noId
        it "keeps id null otherwise" $ \env ->
            forM_ (take 3 bodies) $ \b -> raw env legacy_hdrs b >>= nullId

    describe "error messages" $
        it "shorten the client values they quote" $ \env -> do
            let long_name = T.replicate 6000 "x"
                req = modernReq 35 "tools/call" ["name" .= long_name]
            resp <- postWith env (modernHeaders "tools/call" (Just "echo")) req
            (code, e) <- expectError 400 (num 35) resp
            code `shouldBe` hEADER_MISMATCH
            case KM.lookup "message" e of
                Just (Aeson.String m) -> do
                    T.length m `shouldSatisfy` (< 200)
                    ("\8230" `T.isInfixOf` m) `shouldBe` True
                other -> expectationFailure ("expected a message, got " <> show other)
            resp2 <- postWith env (modernHeaders "tools/call" (Just "region-tool") <> [("Mcp-Param-Region", BSC.pack (replicate 6000 'y'))]) (modernReq 36 "tools/call" ["name" .= ("region-tool" :: Text), "arguments" .= object ["region" .= ("us" :: Text)]])
            (_, e2) <- expectError 400 (num 36) resp2
            (KM.lookup "message" e2 >>= \case Aeson.String m -> Just (T.length m < 200); _ -> Nothing) `shouldBe` Just True

    describe "repeated headers" $ do
        let call_req = modernReq 26 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]]
            without names = filter ((`notElem` names) . fst)
        it "rejects Mcp-Name sent twice with different values" $ \env -> do
            resp <- postWith env (modernHeaders "tools/call" (Just "echo") <> [("Mcp-Name", "add")]) call_req
            errorCodeOf 400 (num 26) resp `shouldReturn` hEADER_MISMATCH
        it "rejects Mcp-Method sent twice with different values" $ \env -> do
            resp <- postWith env (modernHeaders "tools/call" (Just "echo") <> [("mcp-method", "tools/list")]) call_req
            errorCodeOf 400 (num 26) resp `shouldReturn` hEADER_MISMATCH
        it "rejects MCP-Protocol-Version sent twice with different values" $ \env -> do
            resp <- postWith env (modernHeaders "tools/call" (Just "echo") <> [("MCP-Protocol-Version", "2025-06-18")]) call_req
            errorCodeOf 400 (num 26) resp `shouldReturn` hEADER_MISMATCH
        it "accepts a header repeated with the same value" $ \env -> do
            _ <- expectResult =<< postWith env (modernHeaders "tools/call" (Just "echo") <> [("Mcp-Name", " echo"), ("Mcp-Name", "=?base64?ZWNobw==?=")]) call_req
            pure ()
        it "rejects conflicting version headers on a legacy request" $ \env -> do
            let hdrs = without ["MCP-Protocol-Version", "Mcp-Method"] (modernHeaders "tools/list" Nothing)
                        <> [("MCP-Protocol-Version", "2025-06-18"), ("MCP-Protocol-Version", "2026-07-28")]
            resp <- postWith env hdrs (toJSON (createListToolsRequest 27))
            errorCodeOf 400 (num 27) resp `shouldReturn` iNVALID_REQUEST

    describe "malformed bodies" $ do
        it "answers a tools/call without a string name with -32602" $ \env -> do
            resp <- postWith env (modernHeaders "tools/call" (Just "echo")) (modernReq 28 "tools/call" ["name" .= (5 :: Int)])
            errorCodeOf 400 (num 28) resp `shouldReturn` iNVALID_PARAMS
        it "answers a resources/read without a uri with -32602" $ \env -> do
            resp <- postWith env (modernHeaders "resources/read" (Just "res://known")) (modernReq 29 "resources/read" [])
            errorCodeOf 400 (num 29) resp `shouldReturn` iNVALID_PARAMS
        it "answers a POSTed response with a modern header accurately" $ \env -> do
            let answer = object ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int), "result" .= object []]
            resp <- postWith env (modernHeaders "tools/list" Nothing) answer
            statusOf resp `shouldBe` 400
            body <- bodyJSON resp
            field "id" body `shouldBe` Nothing
            (field "error" body >>= field "code") `shouldBe` Just (num iNVALID_REQUEST)
            (field "error" body >>= field "message" >>= \case Aeson.String m -> Just ("no server-to-client requests" `T.isInfixOf` m); _ -> Nothing)
                `shouldBe` Just True

    describe "protocol version" $ do
        it "answers an unsupported version with -32022 even when the rest of _meta is incomplete" $ \env -> do
            let meta = object ["io.modelcontextprotocol/protocolVersion" .= ("2099-01-01" :: Text)]
                hdrs = filter ((/= "MCP-Protocol-Version") . fst) (modernHeaders "tools/list" Nothing) <> [("MCP-Protocol-Version", "2099-01-01")]
            resp <- postWith env hdrs (modernReqMeta 31 "tools/list" [] meta)
            errorCodeOf 400 (num 31) resp `shouldReturn` uNSUPPORTED_PROTOCOL_VERSION
        it "explains a legacy revision named in _meta" $ \env -> do
            let meta = object ["io.modelcontextprotocol/protocolVersion" .= ("2025-06-18" :: Text), "io.modelcontextprotocol/clientCapabilities" .= object []]
                hdrs = filter ((/= "MCP-Protocol-Version") . fst) (modernHeaders "tools/list" Nothing) <> [("MCP-Protocol-Version", "2025-06-18")]
            resp <- postWith env hdrs (modernReqMeta 32 "tools/list" [] meta)
            (code, e) <- expectError 400 (num 32) resp
            code `shouldBe` uNSUPPORTED_PROTOCOL_VERSION
            KM.lookup "data" e
                `shouldBe` Just
                    ( object
                        [ "supported" .= ["2026-07-28", "2025-06-18" :: Text]
                        , "requested" .= ("2025-06-18" :: Text)
                        , "initializeOnly" .= ["2025-06-18" :: Text]
                        ]
                    )
            (KM.lookup "message" e >>= \case Aeson.String m -> Just ("only through initialize" `T.isInfixOf` m); _ -> Nothing)
                `shouldBe` Just True
        it "answers an unsupported version with -32022, supported and requested" $ \env -> do
            let meta = object ["io.modelcontextprotocol/protocolVersion" .= ("2099-01-01" :: Text), "io.modelcontextprotocol/clientCapabilities" .= object []]
                hdrs = filter ((/= "MCP-Protocol-Version") . fst) (modernHeaders "tools/list" Nothing) <> [("MCP-Protocol-Version", "2099-01-01")]
            resp <- postWith env hdrs (modernReqMeta 30 "tools/list" [] meta)
            (code, e) <- expectError 400 (num 30) resp
            code `shouldBe` uNSUPPORTED_PROTOCOL_VERSION
            KM.lookup "data" e
                `shouldBe` Just (object ["supported" .= ["2026-07-28", "2025-06-18" :: Text], "requested" .= ("2099-01-01" :: Text)])

    describe "_meta validation" $ do
        let invalid env params = do
                resp <- postWith env (modernHeaders "tools/list" Nothing) (rawReq 40 "tools/list" params)
                errorCodeOf 400 (num 40) resp `shouldReturn` iNVALID_PARAMS
            v = "io.modelcontextprotocol/protocolVersion"
            c = "io.modelcontextprotocol/clientCapabilities"
        it "rejects a request without params (classified by its header)" $ \env ->
            invalid env Aeson.Null
        it "rejects params without _meta" $ \env -> invalid env (object [])
        it "rejects a _meta that is not an object" $ \env -> invalid env (object ["_meta" .= (1 :: Int)])
        it "rejects a missing protocol version" $ \env -> invalid env (object ["_meta" .= object [c .= object []]])
        it "rejects a protocol version that is not a string" $ \env ->
            invalid env (object ["_meta" .= object [v .= (1 :: Int), c .= object []]])
        it "rejects missing client capabilities" $ \env ->
            invalid env (object ["_meta" .= object [v .= ("2026-07-28" :: Text)]])
        it "rejects client capabilities that are not an object" $ \env ->
            invalid env (object ["_meta" .= object [v .= ("2026-07-28" :: Text), c .= ([] :: [Int])]])
        it "rejects an unknown log level" $ \env ->
            invalid env (object ["_meta" .= object [v .= ("2026-07-28" :: Text), c .= object [], "io.modelcontextprotocol/logLevel" .= ("loud" :: Text)]])
        it "rejects server/discover without _meta" $ \env -> do
            resp <- postWith env (modernHeaders "server/discover" Nothing) (rawReq 41 "server/discover" (object []))
            errorCodeOf 400 (num 41) resp `shouldReturn` iNVALID_PARAMS
        it "rejects a null id" $ \env -> do
            let req = object ["jsonrpc" .= ("2.0" :: Text), "id" .= Aeson.Null, "method" .= ("tools/list" :: Text), "params" .= object ["_meta" .= metaWith (object [])]]
            resp <- postWith env (modernHeaders "tools/list" Nothing) req
            statusOf resp `shouldBe` 400
            body <- bodyJSON resp
            -- The id could not be used, so the 2026-07-28 error has none.
            field "id" body `shouldBe` Nothing
            (field "error" body >>= field "code") `shouldBe` Just (num iNVALID_REQUEST)

    describe "methods" $ do
        it "answers an unknown method with 404 and -32601" $ \env -> do
            resp <- postModern env (modernReq 50 "unknown/method" [])
            errorCodeOf 404 (num 50) resp `shouldReturn` mETHOD_NOT_FOUND
        it "answers the removed methods with 404 and -32601" $ \env ->
            forM_ ["initialize", "ping", "logging/setLevel", "resources/subscribe", "resources/unsubscribe"] $ \m -> do
                resp <- postModern env (modernReq 51 m [])
                errorCodeOf 404 (num 51) resp `shouldReturn` mETHOD_NOT_FOUND
        it "does not initialize on a modern initialize" $ \env -> do
            _ <- postModern env (modernReq 52 "initialize" ["protocolVersion" .= ("2026-07-28" :: Text), "capabilities" .= object [], "clientInfo" .= object ["name" .= ("c" :: Text), "version" .= ("1" :: Text)]])
            mcp_server_initialized <$> readMVar (env_state env) `shouldReturn` False
            readIORef (env_init_calls env) `shouldReturn` 0
        it "accepts modern notifications with 202" $ \env -> do
            let notif m = object ["jsonrpc" .= ("2.0" :: Text), "method" .= (m :: Text), "params" .= object ["_meta" .= metaWith (object [])]]
            forM_ ["notifications/initialized", "notifications/cancelled"] $ \m -> do
                resp <- postWith env (modernHeaders m Nothing) (notif m)
                statusOf resp `shouldBe` 202
                simpleBody resp `shouldBe` ""
            mcp_server_initialized <$> readMVar (env_state env) `shouldReturn` False
        it "answers 406 when Accept excludes application/json" $ \env -> do
            let hdrs = filter ((/= "Accept") . fst) (modernHeaders "tools/list" Nothing) <> [("Accept", "text/event-stream")]
            resp <- postWith env hdrs (modernReq 53 "tools/list" [])
            statusOf resp `shouldBe` 406
        it "accepts a request without an Accept header" $ \env -> do
            let hdrs = filter ((/= "Accept") . fst) (modernHeaders "tools/list" Nothing)
            _ <- expectResult =<< postWith env hdrs (modernReq 54 "tools/list" [])
            pure ()

    describe "handler-set fields and extensions" $ do
        it "serves skills/list through the fallback for a client that declared the extension" $ \env -> do
            let caps = object ["extensions" .= object ["io.modelcontextprotocol/skills" .= object ["directoryRead" .= True]]]
            res <- expectResult =<< postModern env (modernReqMeta 60 "skills/list" [] (metaWith caps))
            res
                `shouldBe` object
                    [ "skills" .= [object ["name" .= ("haskell" :: Text)]]
                    , "clientSettings" .= object ["directoryRead" .= True]
                    , "ttlMs" .= (60000 :: Int)
                    , "cacheScope" .= ("public" :: Text)
                    , "resultType" .= ("complete" :: Text)
                    , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                    ]
        it "answers skills/list with -32021 for a client without the extension" $ \env -> do
            resp <- postModern env (modernReq 61 "skills/list" [])
            (code, e) <- expectError 400 (num 61) resp
            code `shouldBe` mISSING_REQUIRED_CLIENT_CAPABILITY
            KM.lookup "data" e
                `shouldBe` Just (object ["requiredCapabilities" .= object ["extensions" .= object ["io.modelcontextprotocol/skills" .= object []]]])
        it "keeps a handler's resultType" $ \env -> do
            res <- expectResult =<< postModern env (modernReq 62 "tasks/get" [])
            field "resultType" res `shouldBe` Just "task"
            field "ttlMs" res `shouldBe` Nothing
        it "keeps a handler's server info" $ \env -> do
            res <- expectResult =<< postModern env (modernReq 63 "custom/own-meta" [])
            (field "_meta" res >>= field "io.modelcontextprotocol/serverInfo")
                `shouldBe` Just (object ["name" .= ("other" :: Text), "version" .= ("9" :: Text)])
        it "lets a handler require a capability (-32021) and runs it when declared" $ \env -> do
            resp <- postModern env (modernReq 64 "tools/call" ["name" .= ("sampling-tool" :: Text)])
            (code, e) <- expectError 400 (num 64) resp
            code `shouldBe` mISSING_REQUIRED_CLIENT_CAPABILITY
            KM.lookup "data" e `shouldBe` Just (object ["requiredCapabilities" .= object ["sampling" .= object []]])
            res <- expectResult =<< postModern env (modernReqMeta 65 "tools/call" ["name" .= ("sampling-tool" :: Text)] (metaWith (object ["sampling" .= object []])))
            field "isError" res `shouldBe` Just (Aeson.Bool False)

    describe "result shapes and cursors" $ do
        let legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
            legacyResult env v = do
                resp <- postWith env legacy_hdrs v
                statusOf resp `shouldBe` 200
                case sseMessages resp of
                    [m] -> pure m
                    other -> fail ("expected one SSE message, got " <> show other)
        it "answers a legacy logging/setLevel with {}" $ \env -> do
            m <- legacyResult env (toJSON (createSetLevelRequest 80 Info))
            field "result" m `shouldBe` Just (object [])
        it "sends a legacy null result as {}" $ \env -> do
            m <- legacyResult env (rawReq 81 "custom/null" (object []))
            field "result" m `shouldBe` Just (object [])
        it "answers a modern result that is not an object with -32603" $ \env -> do
            resp <- postModern env (modernReq 82 "custom/array" [])
            errorCodeOf 200 (num 82) resp `shouldReturn` iNTERNAL_ERROR
        it "answers a cursor for tools/list with -32602 in both eras" $ \env -> do
            resp <- postModern env (modernReq 83 "tools/list" ["cursor" .= ("page-2" :: Text)])
            errorCodeOf 200 (num 83) resp `shouldReturn` iNVALID_PARAMS
            m <- legacyResult env (rawReq 84 "tools/list" (object ["cursor" .= ("page-2" :: Text)]))
            (field "error" m >>= field "code") `shouldBe` Just (num iNVALID_PARAMS)

    describe "error data" $ do
        it "does not attach data to a different error" $ \env -> do
            resp <- postModern env (modernReq 72 "tools/call" ["name" .= ("stale-data-tool" :: Text)])
            (code, e) <- expectError 200 (num 72) resp
            code `shouldBe` iNVALID_PARAMS
            KM.lookup "data" e `shouldBe` Nothing
        it "does not attach data to the -32601 after a declining fallback" $ \env -> do
            resp <- postModern env (modernReq 73 "declines/after-check" [])
            (code, e) <- expectError 404 (num 73) resp
            code `shouldBe` mETHOD_NOT_FOUND
            KM.lookup "data" e `shouldBe` Nothing
        it "attaches data on the legacy SSE path" $ \env -> do
            let legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
            resp <- postWith env legacy_hdrs (toJSON (createReadResourceRequest 74 "res://missing"))
            statusOf resp `shouldBe` 200
            case sseMessages resp of
                [v] -> do
                    (field "error" v >>= field "code") `shouldBe` Just (num rESOURCE_NOT_FOUND)
                    (field "error" v >>= field "data") `shouldBe` Just (object ["uri" .= ("res://missing" :: Text)])
                other -> expectationFailure ("expected one SSE message, got " <> show other)
            mcp_error_data <$> readMVar (env_state env) `shouldReturn` Nothing

    describe "server-to-client requests" $ do
        it "answers ProcessClientInput with -32021 when the capability is missing" $ \env -> do
            resp <- postModern env (modernReq 70 "tools/call" ["name" .= ("ask-tool" :: Text)])
            (code, e) <- expectError 400 (num 70) resp
            code `shouldBe` mISSING_REQUIRED_CLIENT_CAPABILITY
            KM.lookup "data" e `shouldBe` Just (object ["requiredCapabilities" .= object ["elicitation" .= object []]])
            IM.null . mcp_pending_responses <$> readMVar (env_state env) `shouldReturn` True
        it "answers ProcessClientInput with -32603 when the capability is declared" $ \env -> do
            resp <- postModern env (modernReqMeta 71 "tools/call" ["name" .= ("ask-tool" :: Text)] (metaWith (object ["elicitation" .= object []])))
            errorCodeOf 200 (num 71) resp `shouldReturn` iNTERNAL_ERROR
            IM.null . mcp_pending_responses <$> readMVar (env_state env) `shouldReturn` True

    describe "request context and statelessness" $ do
        it "builds the request context from the request's _meta" $ \env -> do
            let caps = object ["elicitation" .= object ["url" .= object []], "extensions" .= object ["com.example/x" .= object []]]
                meta = object
                    [ "io.modelcontextprotocol/protocolVersion" .= ("2026-07-28" :: Text)
                    , "io.modelcontextprotocol/clientCapabilities" .= caps
                    , "io.modelcontextprotocol/logLevel" .= ("debug" :: Text)
                    ]
            res <- expectResult =<< postModern env (modernReqMeta 80 "tools/call" ["name" .= ("context-tool" :: Text)] meta)
            let sc k = field "structuredContent" res >>= field k
            sc "era" `shouldBe` Just "ModernEra"
            sc "protocolVersion" `shouldBe` Just "2026-07-28"
            sc "capabilitiesRaw" `shouldBe` Just caps
            (sc "capabilities" >>= field "extensions") `shouldBe` Just (object ["com.example/x" .= object []])
            (sc "capabilities" >>= field "elicitation") `shouldBe` Just (object [])
            sc "logLevel" `shouldBe` Just "debug"
            sc "hasHeaders" `shouldBe` Just (Aeson.Bool True)
            sc "mcpMethodHeader" `shouldBe` Just "tools/call"
            mcp_request_context <$> readMVar (env_state env) `shouldReturn` Nothing

        it "works on a fresh server and leaves the session state alone" $ \env -> do
            st_before <- readMVar (env_state env)
            _ <- expectResult =<< postModern env (modernReq 81 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]])
            _ <- expectResult =<< postModern env (modernReqMeta 82 "server/discover" [] (metaWith (object ["roots" .= object []])))
            st_after <- readMVar (env_state env)
            mcp_server_initialized st_after `shouldBe` False
            mcp_client_capabilities st_after `shouldBe` Nothing
            mcp_log_level st_after `shouldBe` mcp_log_level st_before
            mcp_error_data st_after `shouldBe` Nothing
            readIORef (env_init_calls env) `shouldReturn` 0

        it "is not affected by another client's initialize and setLevel" $ \env -> do
            let legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
            r1 <- postWith env legacy_hdrs (toJSON createInitializeRequest)
            statusOf r1 `shouldBe` 200
            r2 <- postWith env legacy_hdrs (toJSON (createSetLevelRequest 2 Emergency))
            statusOf r2 `shouldBe` 200
            res <- expectResult =<< postModern env (modernReq 83 "tools/call" ["name" .= ("context-tool" :: Text)])
            let sc k = field "structuredContent" res >>= field k
            sc "capabilitiesRaw" `shouldBe` Just (object [])
            sc "logLevel" `shouldBe` Just Aeson.Null
            sc "protocolVersion" `shouldBe` Just "2026-07-28"
            mcp_server_initialized <$> readMVar (env_state env) `shouldReturn` True

-- ---------------------------------------------------------------------------
-- Authentication comes first
-- ---------------------------------------------------------------------------

authenticationSpec :: Spec
authenticationSpec = describe "authenticated transport" $ around (withModern authTransport) $ do
    it "answers an unauthenticated modern request with 401 before any era logic" $ \env -> do
        let unauth = env{env_auth = []}
        r1 <- postModern unauth (modernReq 1 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]])
        statusOf r1 `shouldBe` 401
        simpleBody r1 `shouldBe` encode (object ["error" .= ("Authentication error" :: Text)])
        -- Even a request with bad _meta and bad headers gets 401.
        r2 <- send (env_app env) HTTP.methodPost "/mcp" [("Content-Type", "application/json"), ("MCP-Protocol-Version", "2099-01-01")] (encode (rawReq 2 "server/discover" (object [])))
        statusOf r2 `shouldBe` 401
        r3 <- postModern env{env_auth = [("Authorization", "Bearer not-a-token")]} (modernReq 3 "server/discover" [])
        statusOf r3 `shouldBe` 401
        readIORef (env_init_calls env) `shouldReturn` 0

    it "gives a modern handler the authenticated user" $ \env -> do
        res <- expectResult =<< postModern env (modernReq 4 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("x" :: Text)]])
        field "isError" res `shouldBe` Just (Aeson.Bool False)
        mcp_current_user <$> readMVar (env_state env) `shouldReturn` Nothing

-- ---------------------------------------------------------------------------
-- Both eras on one server
-- ---------------------------------------------------------------------------

interleavingSpec :: Spec
interleavingSpec = describe "both eras on one server" $
    it "keeps the legacy bytes when modern requests are interleaved" $ do
        let legacy_requests =
                [ encode (toJSON createInitializeRequest)
                , encode (toJSON (createListToolsRequest 2))
                , "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"skills/list\",\"params\":{}}"
                ]
            modern_requests =
                [ ("server/discover", modernReq 100 "server/discover" [])
                , ("tools/list", modernReq 101 "tools/list" [])
                , ("initialize", modernReq 102 "initialize" [])
                ]
        -- A server that only sees legacy traffic ...
        alone <- do
            (jwt, app) <- createTestAppWithJWT
            auth <- token jwt
            mapM (fmap simpleBody . legacyPost app auth) legacy_requests
        -- ... and one where every legacy request follows a modern one.
        (mixed, modern_statuses) <- do
            (jwt, app) <- createTestAppWithJWT
            auth <- token jwt
            fmap unzip $ forM_' (zip legacy_requests modern_requests) $ \(legacy, (m, modern)) -> do
                mr <- send app HTTP.methodPost "/mcp" (modernHeaders m Nothing <> auth) (encode modern)
                lr <- legacyPost app auth legacy
                pure (simpleBody lr, statusOf mr)
        mixed `shouldBe` alone
        modern_statuses `shouldBe` [200, 200, 404]
        -- The legacy answers really are the pinned SSE frames.
        forM_ alone $ \b -> LBS.take 21 b `shouldBe` "event: message\ndata:{"
  where
    forM_' xs f = mapM f xs
    token jwt = do
        tok <- AuthServer.makeJWT (TestUser "mixed-user" "Mixed User" "mixed@example.com") jwt Nothing
        case tok of
            Left err -> fail (show err)
            Right t -> pure [("Authorization", "Bearer " <> LBS.toStrict t)]
    legacyPost app auth body =
        send
            app
            HTTP.methodPost
            "/mcp"
            ([("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")] <> auth)
            body

-- ---------------------------------------------------------------------------
-- The legacy MCP-Protocol-Version rule (2025-06-18)
-- ---------------------------------------------------------------------------

legacyVersionHeaderSpec :: Spec
legacyVersionHeaderSpec = describe "MCP-Protocol-Version on legacy requests" $
    forM_ [authTransport, simpleTransport] $ \t -> describe (transport_name t) $ around (withModern t) $ do
        let legacy_hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
            list_req = toJSON (createListToolsRequest 7)
        it "serves 2025-06-18, the tolerated 2025-03-26 and a missing header" $ \env -> do
            forM_ ["2025-03-26", "2025-06-18"] $ \v -> do
                resp <- postWith env (legacy_hdrs <> [("MCP-Protocol-Version", v)]) list_req
                statusOf resp `shouldBe` 200
                contentType resp `shouldBe` Just "text/event-stream"
            resp <- postWith env legacy_hdrs list_req
            statusOf resp `shouldBe` 200
        it "answers an unsupported revision with 400" $ \env -> do
            resp <- postWith env (legacy_hdrs <> [("MCP-Protocol-Version", "1999-01-01")]) list_req
            (code, e) <- expectError 400 (num 7) resp
            code `shouldBe` iNVALID_REQUEST
            (KM.lookup "data" e >>= field "requested") `shouldBe` Just "1999-01-01"
            (KM.lookup "data" e >>= field "supported") `shouldBe` Just (toJSON ["2025-06-18" :: Text])
        it "answers 2025-11-25, which initialize never negotiates, with 400" $ \env -> do
            resp <- postWith env (legacy_hdrs <> [("MCP-Protocol-Version", "2025-11-25")]) list_req
            errorCodeOf 400 (num 7) resp `shouldReturn` iNVALID_REQUEST
        it "answers a notification with an unsupported revision with 400" $ \env -> do
            let notif = object ["jsonrpc" .= ("2.0" :: Text), "method" .= ("notifications/initialized" :: Text)]
            resp <- postWith env (legacy_hdrs <> [("MCP-Protocol-Version", "1999-01-01")]) notif
            statusOf resp `shouldBe` 400
        it "treats a request with a modern header but no _meta as a malformed modern request" $ \env -> do
            resp <- postWith env (legacy_hdrs <> [("MCP-Protocol-Version", "2026-07-28")]) list_req
            errorCodeOf 400 (num 7) resp `shouldReturn` iNVALID_PARAMS

-- ---------------------------------------------------------------------------
-- subscriptions/listen
-- ---------------------------------------------------------------------------

listenSpec :: Spec
listenSpec = describe "subscriptions/listen" $ do
    let listen_req = modernReq 90 "subscriptions/listen" ["notifications" .= object ["toolsListChanged" .= True]]
        core st hdrs v =
            handleMCPHTTPRequest st Nothing $
                MCPHTTPRequest HTTP.methodPost hdrs (pure (encode v))
    it "acknowledges with an empty filter on a stream that stays open" $ do
        (st, _) <- newModernState
        resp <- core st (modernHeaders "subscriptions/listen" Nothing) listen_req
        HTTP.statusCode (mcp_http_status resp) `shouldBe` 200
        lookup "Content-Type" (mcp_http_response_headers resp) `shouldBe` Just "text/event-stream"
        lookup "X-Accel-Buffering" (mcp_http_response_headers resp) `shouldBe` Just "no"
        case mcp_http_response_body resp of
            MCPHTTPBodySSE (EventYield ack (EventAwait _)) ->
                toJSON ack
                    `shouldBe` object
                        [ "jsonrpc" .= ("2.0" :: Text)
                        , "method" .= ("notifications/subscriptions/acknowledged" :: Text)
                        , "params"
                            .= object
                                [ "_meta" .= object ["io.modelcontextprotocol/subscriptionId" .= (90 :: Int)]
                                , "notifications" .= object []
                                ]
                        ]
            _ -> expectationFailure "expected the acknowledgement followed by a wait"
    it "answers 404 and -32601 when the server offers nothing to subscribe to" $ do
        (st, _) <- newModernState
        let no_listen = ServerCapabilities Nothing Nothing Nothing (Just (ToolsCapability Nothing)) Nothing Nothing Nothing
        modifyMVar_ st $ \s -> pure s{mcp_server_capabilities = no_listen}
        app <- fst <$> transport_app simpleTransport st
        resp <- send app HTTP.methodPost "/mcp" (modernHeaders "subscriptions/listen" Nothing) (encode listen_req)
        errorCodeOf 404 (num 90) resp `shouldReturn` mETHOD_NOT_FOUND
    forM_ [authTransport, simpleTransport] $ \t ->
        it ("requires a notifications object (" <> transport_name t <> ")") $ do
            (st, _) <- newModernState
            (app, auth) <- transport_app t st
            forM_
                [ []
                , ["notifications" .= True]
                , ["notifications" .= object ["toolsListChanged" .= ("yes" :: Text)]]
                , ["notifications" .= object ["resourceSubscriptions" .= (5 :: Int)]]
                , ["notifications" .= object ["resourceSubscriptions" .= [toJSON (1 :: Int)]]]
                ]
                $ \ps -> do
                resp <- send app HTTP.methodPost "/mcp" (modernHeaders "subscriptions/listen" Nothing <> auth) (encode (modernReq 91 "subscriptions/listen" ps))
                errorCodeOf 200 (num 91) resp `shouldReturn` iNVALID_PARAMS
    it "ignores unknown filter members and defaults to a 30-minute lifetime" $ do
        (st, _) <- newModernState
        mcp_listen_max_lifetime_ms <$> readMVar st `shouldReturn` Just 1800000
        let req = modernReq 92 "subscriptions/listen" ["notifications" .= object ["toolsListChanged" .= True, "resourceSubscriptions" .= ["file:///a" :: Text], "futureThing" .= (1 :: Int)]]
        forM_ [["toolsListChanged" .= Aeson.Null], ["resourceSubscriptions" .= Aeson.Null, "promptsListChanged" .= Aeson.Null]] $ \members -> do
            nresp <- core st (modernHeaders "subscriptions/listen" Nothing) (modernReq 93 "subscriptions/listen" ["notifications" .= object members])
            lookup "Content-Type" (mcp_http_response_headers nresp) `shouldBe` Just "text/event-stream"
        resp <- core st (modernHeaders "subscriptions/listen" Nothing) req
        HTTP.statusCode (mcp_http_status resp) `shouldBe` 200
        lookup "Content-Type" (mcp_http_response_headers resp) `shouldBe` Just "text/event-stream"
    it "ends the subscription gracefully when its lifetime has passed" $ do
        (st, _) <- newModernState
        modifyMVar_ st $ \s -> pure s{mcp_listen_max_lifetime_ms = Just 1}
        resp <- core st (modernHeaders "subscriptions/listen" Nothing) listen_req
        case mcp_http_response_body resp of
            MCPHTTPBodySSE stream -> do
                msgs <- runStream (20 :: Int) stream
                map toJSON msgs
                    `shouldBe` [ toJSON (subscriptionAcknowledgement (RequestId (toJSON (90 :: Int))))
                               , object
                                    [ "jsonrpc" .= ("2.0" :: Text)
                                    , "id" .= (90 :: Int)
                                    , "result"
                                        .= object
                                            [ "resultType" .= ("complete" :: Text)
                                            , "_meta"
                                                .= object
                                                    [ "io.modelcontextprotocol/subscriptionId" .= (90 :: Int)
                                                    , "io.modelcontextprotocol/serverInfo" .= expectedServerInfo
                                                    ]
                                            ]
                                    ]
                               ]
            _ -> expectationFailure "expected an SSE stream"
    -- The deadline used to be start + lifetime * 10^6 in Word64
    -- nanoseconds: Just maxBound, or anything from 18446744073710 ms (where
    -- the product passes 2^64) on, wrapped around to a deadline just after
    -- the start, and the stream closed right after its acknowledgement.
    forM_ [maxBound, 18446744073710, 18446744073711] $ \lifetime ->
        it ("keeps the subscription open with a lifetime of " <> show lifetime <> " ms") $ do
            (st, _) <- newModernState
            modifyMVar_ st $ \s -> pure s{mcp_listen_max_lifetime_ms = Just lifetime}
            resp <- core st (modernHeaders "subscriptions/listen" Nothing) listen_req
            case mcp_http_response_body resp of
                MCPHTTPBodySSE (EventYield _ack rest) -> do
                    -- Driven for 300 ms, the stream is still waiting (for
                    -- the next keep-alive, 15 s away): neither the closing
                    -- message nor the end has come.
                    ended <- timeout 300000 (untilMessageOrEnd rest)
                    case ended of
                        Nothing -> pure ()
                        Just () -> expectationFailure "the stream did not stay open"
                _ -> expectationFailure "expected the acknowledgement followed by a wait"
  where
    -- Wait through keep-alives until the stream yields a message or ends.
    untilMessageOrEnd = \case
        EventAwait next -> next >>= untilMessageOrEnd
        EventKeepAlive rest -> untilMessageOrEnd rest
        _ -> pure ()
    -- Run a stream to its end (at most n steps), collecting its messages.
    runStream n stream
        | n <= 0 = fail "the stream did not end"
        | otherwise = case stream of
            EventStop -> pure []
            EventYield m rest -> (m :) <$> runStream (n - 1) rest
            EventKeepAlive rest -> runStream (n - 1) rest
            EventAwait next -> next >>= runStream (n - 1)
            EventScoped acquire -> do
                (rest, release) <- acquire
                runStream (n - 1) rest <* release

-- ---------------------------------------------------------------------------
-- stdio
-- ---------------------------------------------------------------------------

stdioSpec :: Spec
stdioSpec = describe "stdio transport" $ do
    let withServer k = do
            (st, calls) <- newModernState
            s <- readMVar st
            withStdioServerState s $ \(h_read, h_write) -> k (h_read, h_write, calls)
    it "serves modern requests without initialize" $ withServer $ \(h_read, h_write, calls) -> do
        sendMsg h_write (modernReq 1 "tools/call" ["name" .= ("echo" :: Text), "arguments" .= object ["message" .= ("hi" :: Text)]])
        v <- recv h_read
        field "result" v
            `shouldBe` Just
                ( object
                    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= ("hi" :: Text)]]
                    , "isError" .= False
                    , "resultType" .= ("complete" :: Text)
                    , "_meta" .= object ["io.modelcontextprotocol/serverInfo" .= expectedServerInfo]
                    ]
                )
        sendMsg h_write (modernReq 2 "server/discover" [])
        d <- recv h_read
        (field "result" d >>= field "supportedVersions") `shouldBe` Just (toJSON ["2026-07-28", "2025-06-18" :: Text])
        -- A legacy request is still gated: nobody sent initialize.
        sendMsg h_write (toJSON (createListToolsRequest 3))
        l <- recv h_read
        (field "error" l >>= field "code") `shouldBe` Just (num (-32002))
        readIORef calls `shouldReturn` 0

    it "reports modern errors" $ withServer $ \(h_read, h_write, _) -> do
        let code_of v = field "error" v >>= field "code"
        sendMsg h_write (rawReq 1 "tools/list" (object ["_meta" .= object ["io.modelcontextprotocol/protocolVersion" .= ("2026-07-28" :: Text)]]))
        (code_of <$> recv h_read) `shouldReturn` Just (num iNVALID_PARAMS)
        sendMsg h_write (modernReqMeta 2 "tools/list" [] (object ["io.modelcontextprotocol/protocolVersion" .= ("2099-01-01" :: Text), "io.modelcontextprotocol/clientCapabilities" .= object []]))
        (code_of <$> recv h_read) `shouldReturn` Just (num uNSUPPORTED_PROTOCOL_VERSION)
        sendMsg h_write (modernReqMeta 22 "tools/list" [] (object ["io.modelcontextprotocol/protocolVersion" .= ("2025-06-18" :: Text)]))
        lv <- recv h_read
        (field "error" lv >>= field "data" >>= field "initializeOnly") `shouldBe` Just (toJSON ["2025-06-18" :: Text])
        sendMsg h_write (modernReqMeta 21 "tools/list" [] (object ["io.modelcontextprotocol/protocolVersion" .= ("2099-01-01" :: Text)]))
        (code_of <$> recv h_read) `shouldReturn` Just (num uNSUPPORTED_PROTOCOL_VERSION)
        sendMsg h_write (object ["jsonrpc" .= ("2.0" :: Text), "id" .= Aeson.Null, "method" .= ("tools/list" :: Text), "params" .= object ["_meta" .= metaWith (object [])]])
        nid <- recv h_read
        field "id" nid `shouldBe` Nothing
        code_of nid `shouldBe` Just (num iNVALID_REQUEST)
        sendMsg h_write (modernReq 3 "ping" [])
        (code_of <$> recv h_read) `shouldReturn` Just (num mETHOD_NOT_FOUND)
        sendMsg h_write (modernReq 4 "tools/call" ["name" .= ("ask-tool" :: Text)])
        (code_of <$> recv h_read) `shouldReturn` Just (num mISSING_REQUIRED_CLIENT_CAPABILITY)
        -- The server is still alive and initializes normally afterwards.
        sendMsg h_write (toJSON createInitializeRequest)
        i <- recv h_read
        (field "result" i >>= field "protocolVersion") `shouldBe` Just "2025-06-18"

    it "keeps modern requests and the legacy session context apart" $ withServer $ \(h_read, h_write, _) -> do
        let ctx_call i = toJSON (createCallToolRequest i "context-tool" [])
            modern_ctx i caps = modernReqMeta i "tools/call" ["name" .= ("context-tool" :: Text)] (metaWith caps)
            sc v k = field "result" v >>= field "structuredContent" >>= field k
        -- Before initialize: the modern request sees its own _meta.
        sendMsg h_write (modern_ctx 1 (object ["sampling" .= object []]))
        m1 <- recv h_read
        sc m1 "era" `shouldBe` Just "ModernEra"
        sc m1 "capabilitiesRaw" `shouldBe` Just (object ["sampling" .= object []])
        -- A legacy initialize establishes the session.
        sendMsg h_write (toJSON createInitializeRequest)
        _ <- recv h_read
        -- A modern request in between does not see the session ...
        sendMsg h_write (modern_ctx 2 (object []))
        m2 <- recv h_read
        sc m2 "era" `shouldBe` Just "ModernEra"
        sc m2 "protocolVersion" `shouldBe` Just "2026-07-28"
        sc m2 "capabilitiesRaw" `shouldBe` Just (object [])
        -- ... and does not change it: the next legacy request sees initialize's.
        sendMsg h_write (ctx_call 3)
        l3 <- recv h_read
        sc l3 "era" `shouldBe` Just "LegacyEra"
        sc l3 "protocolVersion" `shouldBe` Just "2025-06-18"
        (sc l3 "capabilitiesRaw" >>= field "roots") `shouldBe` Just (object ["listChanged" .= True])
        sc l3 "logLevel" `shouldBe` Just Aeson.Null
        -- And a later modern request still sees only its own _meta.
        sendMsg h_write (modern_ctx 4 (object ["elicitation" .= object []]))
        m4 <- recv h_read
        sc m4 "capabilitiesRaw" `shouldBe` Just (object ["elicitation" .= object []])

    it "attaches error data on legacy requests and uses -32602 for missing capabilities" $ withServer $ \(h_read, h_write, _) -> do
        sendMsg h_write (toJSON createInitializeRequest)
        _ <- recv h_read
        sendMsg h_write (toJSON (createReadResourceRequest 30 "res://missing"))
        r <- recv h_read
        (field "error" r >>= field "code") `shouldBe` Just (num rESOURCE_NOT_FOUND)
        (field "error" r >>= field "data") `shouldBe` Just (object ["uri" .= ("res://missing" :: Text)])
        -- The client's initialize declared no sampling capability.
        sendMsg h_write (toJSON (createCallToolRequest 31 "sampling-tool" []))
        c <- recv h_read
        (field "error" c >>= field "code") `shouldBe` Just (num iNVALID_PARAMS)
        (field "error" c >>= field "data") `shouldBe` Just (object ["requiredCapabilities" .= object ["sampling" .= object []]])
        sendMsg h_write (toJSON (createCallToolRequest 32 "stale-data-tool" []))
        d <- recv h_read
        (field "error" d >>= field "data") `shouldBe` Nothing

    it "acknowledges subscriptions/listen" $ withServer $ \(h_read, h_write, _) -> do
        sendMsg h_write (modernReq 4 "subscriptions/listen" [])
        bad <- recv h_read
        (field "error" bad >>= field "code") `shouldBe` Just (num iNVALID_PARAMS)
        sendMsg h_write (modernReq 5 "subscriptions/listen" ["notifications" .= object ["toolsListChanged" .= True]])
        ack <- recv h_read
        field "method" ack `shouldBe` Just "notifications/subscriptions/acknowledged"
        (field "params" ack >>= field "_meta") `shouldBe` Just (object ["io.modelcontextprotocol/subscriptionId" .= (5 :: Int)])
  where
    recv :: Handle -> IO Value
    recv h = do
        line <- BSC.hGetLine h
        case Aeson.eitherDecodeStrict' line of
            Right v -> pure v
            Left err -> fail ("bad message from the server: " <> err)

-- ---------------------------------------------------------------------------
-- Error data never outlives its request
-- ---------------------------------------------------------------------------

-- | Tools that store error data and then end in every possible way.
leakTools :: [ToolHandler]
leakTools =
    [ tool "leaky-plain" $ pure (ProcessRPCError iNVALID_PARAMS "Leaky")
    , tool "leaky-ask-throw" $
        pure $
            ProcessClientInput "roots/list" (object []) $ \_ -> do
                _ <- store
                throwError "continuation failed"
    , tool "leaky-ask" $ do
        _ <- store
        pure $ ProcessClientInput "roots/list" (object []) $ \_ -> pure (ProcessSuccess (toolTextResult ["answered"]))
    , tool "leaky-throw" $ store >> throwError "boom"
    , tool "leaky-success" $ store >> pure (ProcessSuccess (toolTextResult ["fine"]))
    , tool "leaky-exception" $ store >> liftIO (throwIO (userError "handler crashed"))
    ]
  where
    tool n h = toolHandler n Nothing (InputSchema "object" Nothing Nothing) (const h)
    store :: MCPServerT (ProcessResult CallToolResult)
    store = rpcErrorWithData iNVALID_PARAMS "Leaky" (object ["leaked" .= True])

newLeakState :: IO MCPServerState
newLeakState =
    pure $
        initMCPServerState
            initializeTestState
            Nothing
            Nothing
            (ServerCapabilities Nothing Nothing Nothing (Just (ToolsCapability Nothing)) Nothing Nothing Nothing)
            (Implementation "leak-server" "1" Nothing)
            Nothing
            (withToolHandlers leakTools defaultProcessHandlers)

errorDataLeakSpec :: Spec
errorDataLeakSpec = describe "error data never reaches another request" $ do
    forM_ [authTransport, simpleTransport] $ \t -> describe (transport_name t) $ do
        let withLeak k = do
                st <- newMVar =<< newLeakState
                (app, auth) <- transport_app t st
                calls <- newIORef 0
                k (Env app auth st calls)
            hdrs = [("Content-Type", "application/json"), ("Accept", "application/json, text/event-stream")]
            legacyCall env i n = postWith env hdrs (toJSON (createCallToolRequest i n []))
            -- The later request ends with the same code and message as the
            -- stored data; it must carry no data.
            plainHasNoData env = do
                resp <- legacyCall env 99 "leaky-plain"
                case sseMessages resp of
                    [m] -> do
                        (field "error" m >>= field "message") `shouldBe` Just "Leaky"
                        (field "error" m >>= field "data") `shouldBe` Nothing
                    other -> expectationFailure ("expected one SSE message, got " <> show other)
                mcp_error_data <$> readMVar (env_state env) `shouldReturn` Nothing
            -- Start a request that asks the client, answer it, collect the stream.
            roundTrip env n answer = do
                done <- newEmptyMVar
                _ <- forkIO $ legacyCall env 1 n >>= putMVar done
                pid <- awaitPending (env_state env)
                ack <- postWith env hdrs (answer pid)
                statusOf ack `shouldBe` 202
                takeMVar done
        it "after a continuation that stores data and then fails (the reported case)" $ withLeak $ \env -> do
            resp <- roundTrip env "leaky-ask-throw" $ \pid ->
                object ["jsonrpc" .= ("2.0" :: Text), "id" .= pid, "result" .= object ["roots" .= ([] :: [Value])]]
            (map (\m -> field "error" m >>= field "code") (sseMessages resp) `shouldContain` [Just (num iNTERNAL_ERROR)])
            plainHasNoData env
        it "after a client error answers the server's request" $ withLeak $ \env -> do
            _ <- roundTrip env "leaky-ask" $ \pid ->
                object ["jsonrpc" .= ("2.0" :: Text), "id" .= pid, "error" .= object ["code" .= (-1 :: Int), "message" .= ("no" :: Text)]]
            plainHasNoData env
        it "after a handler that stores data and then throws" $ withLeak $ \env -> do
            _ <- legacyCall env 2 "leaky-throw"
            plainHasNoData env
        it "after a handler that stores data and then succeeds" $ withLeak $ \env -> do
            _ <- legacyCall env 3 "leaky-success"
            plainHasNoData env
        it "after a handler that stores data and then raises an exception" $ withLeak $ \env -> do
            _ <- try @SomeException (legacyCall env 4 "leaky-exception")
            plainHasNoData env
        it "after a modern request that stores data and then throws or asks" $ withLeak $ \env -> do
            _ <- postModern env (modernReq 5 "tools/call" ["name" .= ("leaky-throw" :: Text)])
            plainHasNoData env
            _ <- postModern env (modernReq 6 "tools/call" ["name" .= ("leaky-ask" :: Text)])
            plainHasNoData env

    describe "stdio transport" $ do
        let withLeakStdio k = do
                st <- newLeakState
                withStdioServerState st k
            plainHasNoData h_read h_write = do
                sendMsg h_write (toJSON (createCallToolRequest 99 "leaky-plain" []))
                m <- recvValue h_read
                (field "error" m >>= field "message") `shouldBe` Just "Leaky"
                (field "error" m >>= field "data") `shouldBe` Nothing
            answerServer h_read h_write answer = do
                req <- recvValue h_read
                field "method" req `shouldBe` Just "roots/list"
                sendMsg h_write (answer (field "id" req))
        it "after a continuation that stores data and then fails (the reported case)" $ withLeakStdio $ \(h_read, h_write) -> do
            sendMsg h_write (toJSON createInitializeRequest)
            _ <- recvValue h_read
            sendMsg h_write (toJSON (createCallToolRequest 1 "leaky-ask-throw" []))
            answerServer h_read h_write $ \i -> object ["jsonrpc" .= ("2.0" :: Text), "id" .= i, "result" .= object ["roots" .= ([] :: [Value])]]
            final <- recvValue h_read
            (field "error" final >>= field "code") `shouldBe` Just (num iNTERNAL_ERROR)
            plainHasNoData h_read h_write
        it "after a client error, a throw, a success and a modern request" $ withLeakStdio $ \(h_read, h_write) -> do
            sendMsg h_write (toJSON createInitializeRequest)
            _ <- recvValue h_read
            sendMsg h_write (toJSON (createCallToolRequest 2 "leaky-ask" []))
            answerServer h_read h_write $ \i -> object ["jsonrpc" .= ("2.0" :: Text), "id" .= i, "error" .= object ["code" .= (-1 :: Int), "message" .= ("no" :: Text)]]
            _ <- recvValue h_read
            plainHasNoData h_read h_write
            forM_ ["leaky-throw", "leaky-success"] $ \n -> do
                sendMsg h_write (toJSON (createCallToolRequest 3 n []))
                _ <- recvValue h_read
                plainHasNoData h_read h_write
            sendMsg h_write (modernReq 4 "tools/call" ["name" .= ("leaky-throw" :: Text)])
            _ <- recvValue h_read
            plainHasNoData h_read h_write
  where
    recvValue :: Handle -> IO Value
    recvValue h = do
        line <- BSC.hGetLine h
        case Aeson.eitherDecodeStrict' line of
            Right v -> pure v
            Left err -> fail ("bad message from the server: " <> err)
