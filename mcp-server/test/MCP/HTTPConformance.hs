{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module:      MCP.HTTPConformance
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Streamable HTTP (MCP @2025-06-18@) conformance tests, run against both HTTP
transports: the authenticated 'MCPAPI' and 'simpleHttpApp'.  The tests talk
to the WAI application through "Network.Wai.Test" directly, which lets one
test hold a request open (waiting for client input) while another request
answers it.
-}
module MCP.HTTPConformance (
    httpConformanceSpec,

    -- * Helpers shared with other HTTP tests
    Transport (..),
    authTransport,
    simpleTransport,
    send,
    postJSON,
    jsonHeaders,
    statusOf,
    sseMessages,
    sseError,
    errorCode,
    errorId,
    awaitPending,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
import Control.Monad (forM, forM_)
import Control.Monad.Except (throwError)
import Data.Aeson (Value, encode, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.IORef
import Data.IntMap qualified as IM
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import MCP.Server
import MCP.TestServer (
    TestUser (..),
    initializeTestState,
    mb_handler_finalize,
    mb_handler_init,
    processHandlers,
 )
import MCP.TestUtils (
    createCallToolRequest,
    createInitializeRequest,
    createInitializedNotification,
    createListToolsRequest,
    createPingRequest,
    toRequestId,
 )
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod, setRequestBodyChunks)
import Network.Wai.Test (SRequest (..), SResponse (..), request, runSession, setPath, srequest)
import Servant (Context (..), Proxy (..), serveWithContext)
import Servant.Auth.Server qualified as AuthServer
import Test.Hspec

-- ---------------------------------------------------------------------------
-- Transports under test
-- ---------------------------------------------------------------------------

-- | One HTTP transport, built over a given server state.
data Transport = Transport
    { transport_name :: String
    , transport_app :: MVar MCPServerState -> IO (Application, [HTTP.Header])
    -- ^ The application and the headers that authenticate a request to it
    }

simpleTransport :: Transport
simpleTransport =
    Transport
        { transport_name = "simple HTTP transport"
        , transport_app = \st -> pure (simpleHttpApp st, [])
        }

authTransport :: Transport
authTransport =
    Transport
        { transport_name = "authenticated HTTP transport"
        , transport_app = \st -> do
            key <- AuthServer.generateKey
            let jwt_cfg = AuthServer.defaultJWTSettings key
                ctx = AuthServer.defaultCookieSettings :. jwt_cfg :. EmptyContext
                app = serveWithContext (Proxy @MCPAPI) ctx (mcpAPI st)
            hdrs <- authHeaders jwt_cfg "conformance-user"
            pure (app, hdrs)
        }

authHeaders :: AuthServer.JWTSettings -> Text -> IO [HTTP.Header]
authHeaders jwt_cfg user_id = do
    token <- AuthServer.makeJWT (TestUser user_id "Test User" "test@example.com") jwt_cfg Nothing
    case token of
        Left err -> fail ("failed to create a test JWT: " <> show err)
        Right tok -> pure [("Authorization", "Bearer " <> LBS.toStrict tok)]

-- ---------------------------------------------------------------------------
-- Server state with extra tools
-- ---------------------------------------------------------------------------

{- | The test server's handlers, plus tools that fail with a server error or
ask the client for input.
-}
conformanceHandlers :: ProcessHandlers
conformanceHandlers =
    processHandlers{callToolHandler = Just call_tool}
  where
    call_tool tool_params@(CallToolParams t_name _) = case t_name of
        "server-error-tool" -> throwError "something broke"
        "ask-client-tool" ->
            pure $
                ProcessClientInput "elicitation/create" (object ["message" .= ("name?" :: Text)]) $
                    \answer -> pure $ ProcessSuccess $ toolTextResult [decodeAnswer answer]
        "ask-client-then-fail-tool" ->
            pure $
                ProcessClientInput "elicitation/create" (object ["message" .= ("name?" :: Text)]) $
                    \_ -> throwError "continuation broke"
        _ -> case callToolHandler processHandlers of
            Just h -> h tool_params
            Nothing -> pure $ ProcessRPCError iNVALID_PARAMS "test server has no tools/call"
    decodeAnswer v = case Aeson.fromJSON v of
        Aeson.Success (t :: Text) -> t
        Aeson.Error _ -> "unexpected answer"

newState :: IO (MVar MCPServerState)
newState =
    newMVar $
        initMCPServerState
            initializeTestState
            mb_handler_init
            mb_handler_finalize
            (ServerCapabilities Nothing Nothing Nothing (Just (ToolsCapability Nothing)) Nothing Nothing Nothing)
            (Implementation "conformance-server" "1.0.0" Nothing)
            Nothing
            conformanceHandlers

-- ---------------------------------------------------------------------------
-- Request helpers
-- ---------------------------------------------------------------------------

-- | Send one request to @path@ and collect the complete response.
send ::
    Application -> HTTP.Method -> BS.ByteString -> [HTTP.Header] -> LBS.ByteString -> IO SResponse
send app req_method path hdrs body =
    runSession
        (srequest (SRequest (setPath raw_req path) body))
        app
  where
    raw_req = defaultRequest{requestMethod = req_method, requestHeaders = hdrs}

{- | Send a ping to @/mcp@ whose body records whether the application read
it.
-}
sendTrackingBody :: Application -> HTTP.Method -> [HTTP.Header] -> IO (SResponse, Bool)
sendTrackingBody app req_method hdrs =
    sendTrackingBodyTo app req_method "/mcp" hdrs (encode createPingRequest)

{- | Send a request with the given path and body and record whether the
application read the body.
-}
sendTrackingBodyTo ::
    Application ->
    HTTP.Method ->
    BS.ByteString ->
    [HTTP.Header] ->
    LBS.ByteString ->
    IO (SResponse, Bool)
sendTrackingBodyTo app req_method path hdrs body = do
    body_read <- newIORef False
    chunks <- newIORef [LBS.toStrict body]
    let next_chunk = do
            writeIORef body_read True
            atomicModifyIORef' chunks $ \case
                [] -> ([], "")
                (c : cs) -> (cs, c)
        raw_req =
            setRequestBodyChunks next_chunk $
                setPath defaultRequest{requestMethod = req_method, requestHeaders = hdrs} path
    resp <- runSession (request raw_req) app
    (,) resp <$> readIORef body_read

jsonHeaders :: [HTTP.Header]
jsonHeaders =
    [ ("Content-Type", "application/json")
    , ("Accept", "application/json, text/event-stream")
    ]

-- | POST a JSON value to @/mcp@ with JSON and SSE accepted.
postJSON :: Application -> [HTTP.Header] -> Value -> IO SResponse
postJSON app auth v = send app HTTP.methodPost "/mcp" (jsonHeaders <> auth) (encode v)

statusOf :: SResponse -> Int
statusOf = HTTP.statusCode . simpleStatus

headerOf :: HTTP.HeaderName -> SResponse -> Maybe BS.ByteString
headerOf h = lookup h . simpleHeaders

-- | The JSON payloads of the SSE events in a response body.
sseMessages :: SResponse -> [Value]
sseMessages resp = mapMaybe payload (splitEvents (simpleBody resp))
  where
    splitEvents body
        | LBS.null body = []
        | otherwise =
            let (ev, rest) = breakOn "\n\n" body
             in ev : splitEvents (LBS.drop 2 rest)
    breakOn sep s = go 0
      where
        go n
            | n > LBS.length s = (s, LBS.empty)
            | sep `LBS.isPrefixOf` LBS.drop n s = (LBS.take n s, LBS.drop n s)
            | otherwise = go (n + 1)
    payload ev =
        case filter ("data:" `LBS.isPrefixOf`) (LBSC.lines ev) of
            [d] -> Aeson.decode (LBS.drop 5 d)
            _ -> Nothing

-- | The single JSON-RPC error carried by an SSE response.
sseError :: SResponse -> IO JSONRPCError
sseError resp = case sseMessages resp of
    [v] | Aeson.Success e <- Aeson.fromJSON v -> pure e
    other -> fail ("expected one JSON-RPC error event, got " <> show other)

-- | The JSON-RPC error carried by a plain JSON response body.
bodyError :: SResponse -> IO JSONRPCError
bodyError resp = case Aeson.eitherDecode (simpleBody resp) of
    Right e -> pure e
    Left err -> fail ("expected a JSON-RPC error body: " <> err <> ", got " <> show (simpleBody resp))

errorCode :: JSONRPCError -> Int
errorCode (JSONRPCError _ _ (JSONRPCErrorInfo c _ _)) = c

errorId :: JSONRPCError -> RequestId
errorId (JSONRPCError _ i _) = i

-- | Wait until the server has no pending server-to-client request.
awaitNoPending :: MVar MCPServerState -> IO ()
awaitNoPending st = go (200 :: Int)
  where
    go 0 = expectationFailure "the pending server-to-client request was not removed"
    go n = do
        pending_map <- mcp_pending_responses <$> readMVar st
        if IM.null pending_map then pure () else threadDelay 5000 >> go (n - 1)

-- | Wait until the server has a pending server-to-client request; return its id.
awaitPending :: MVar MCPServerState -> IO Int
awaitPending st = go (200 :: Int)
  where
    go 0 = fail "no pending server-to-client request appeared"
    go n = do
        pending_map <- mcp_pending_responses <$> readMVar st
        case IM.keys pending_map of
            (k : _) -> pure k
            [] -> threadDelay 5000 >> go (n - 1)

-- ---------------------------------------------------------------------------
-- Specs
-- ---------------------------------------------------------------------------

httpConformanceSpec :: Spec
httpConformanceSpec = describe "Streamable HTTP conformance (2025-06-18)" $ do
    forM_ [authTransport, simpleTransport] transportSpec
    authOnlySpec
    lifecycleSpec
    originSpec

-- | Builds a fresh state and application for each test.
withTransport :: Transport -> ((Application, [HTTP.Header], MVar MCPServerState) -> IO a) -> IO a
withTransport t k = do
    st <- newState
    (app, auth) <- transport_app t st
    k (app, auth, st)

transportSpec :: Transport -> Spec
transportSpec t = describe (transport_name t) $ around (withTransport t) $ do
    describe "POST with a request" $ do
        it "answers with 200 and one SSE event, framed as before" $ \(app, auth, _) -> do
            resp <- postJSON app auth (toJSON createPingRequest)
            statusOf resp `shouldBe` 200
            headerOf "Content-Type" resp `shouldBe` Just "text/event-stream"
            let expected =
                    ResponseMessage $
                        JSONRPCResponse rPC_VERSION (toRequestId (1 :: Int)) (object [])
            simpleBody resp
                `shouldBe` "event: message\ndata:" <> encode (toJSON expected) <> "\n\n"

        it "turns a server error into a JSON-RPC internal error (-32603)" $ \(app, auth, _) -> do
            resp <- postJSON app auth (toJSON $ createCallToolRequest 7 "server-error-tool" [])
            statusOf resp `shouldBe` 200
            err <- sseError resp
            errorCode err `shouldBe` iNTERNAL_ERROR
            errorId err `shouldBe` toRequestId (7 :: Int)

        it "answers 406 when Accept excludes text/event-stream" $ \(app, auth, _) -> do
            let hdrs = [("Content-Type", "application/json"), ("Accept", "application/json")]
            resp <- send app HTTP.methodPost "/mcp" (hdrs <> auth) (encode createPingRequest)
            statusOf resp `shouldBe` 406

        it "accepts a request without an Accept header" $ \(app, auth, _) -> do
            let hdrs = [("Content-Type", "application/json")]
            resp <- send app HTTP.methodPost "/mcp" (hdrs <> auth) (encode createPingRequest)
            statusOf resp `shouldBe` 200

    describe "POST with a notification or response" $ do
        it "answers a notification with 202 and no body" $ \(app, auth, _) -> do
            resp <- postJSON app auth (toJSON createInitializedNotification)
            statusOf resp `shouldBe` 202
            simpleBody resp `shouldBe` ""

        it "answers a client error nobody waits for with 400 and an id-less JSON-RPC error" $
            \(app, auth, _) -> do
                let err =
                        JSONRPCError rPC_VERSION (toRequestId (1 :: Int)) $
                            JSONRPCErrorInfo (-1) "declined" Nothing
                resp <- postJSON app auth (toJSON err)
                statusOf resp `shouldBe` 400
                bad <- bodyError resp
                errorCode bad `shouldBe` iNVALID_REQUEST
                errorId bad `shouldBe` RequestId Aeson.Null

        it "answers a notification, response or error with a wrong jsonrpc version with 400" $
            \(app, auth, _) -> do
                let msgs =
                        [ object ["jsonrpc" .= ("1.0" :: Text), "method" .= ("notifications/initialized" :: Text)]
                        , object ["jsonrpc" .= ("1.0" :: Text), "id" .= (1 :: Int), "result" .= object []]
                        , object
                            [ "jsonrpc" .= ("1.0" :: Text)
                            , "id" .= (1 :: Int)
                            , "error" .= object ["code" .= (-1 :: Int), "message" .= ("no" :: Text)]
                            ]
                        ]
                forM_ msgs $ \m -> do
                    resp <- postJSON app auth m
                    statusOf resp `shouldBe` 400
                    bad <- bodyError resp
                    errorCode bad `shouldBe` iNVALID_REQUEST
                    errorId bad `shouldBe` RequestId Aeson.Null

        it "answers a response nobody waits for with 400 and an id-less JSON-RPC error" $ \(app, auth, _) -> do
            let r = JSONRPCResponse rPC_VERSION (toRequestId (42 :: Int)) (toJSON ("x" :: Text))
            resp <- postJSON app auth (toJSON r)
            statusOf resp `shouldBe` 400
            err <- bodyError resp
            errorCode err `shouldBe` iNVALID_REQUEST
            errorId err `shouldBe` RequestId Aeson.Null

        it "delivers a client response to the waiting request and answers it with 202" $
            \(app, auth, st) -> do
                result_var <- newEmptyMVar
                _ <- forkIO $ do
                    r <- postJSON app auth (toJSON $ createCallToolRequest 9 "ask-client-tool" [])
                    putMVar result_var r
                pending_id <- awaitPending st
                let answer = JSONRPCResponse rPC_VERSION (toRequestId pending_id) (toJSON ("Ada" :: Text))
                ack <- postJSON app auth (toJSON answer)
                statusOf ack `shouldBe` 202
                simpleBody ack `shouldBe` ""
                resp <- takeMVar result_var
                statusOf resp `shouldBe` 200
                case sseMessages resp of
                    [server_req, final] -> do
                        Aeson.fromJSON server_req
                            `shouldBe` Aeson.Success
                                ( JSONRPCRequest
                                    rPC_VERSION
                                    (toRequestId pending_id)
                                    "elicitation/create"
                                    (object ["message" .= ("name?" :: Text)])
                                )
                        case Aeson.fromJSON final of
                            Aeson.Success (JSONRPCResponse _ rid res) -> do
                                rid `shouldBe` toRequestId (9 :: Int)
                                Aeson.fromJSON res `shouldBe` Aeson.Success (toolTextResult ["Ada"])
                            Aeson.Error e -> expectationFailure e
                    other -> expectationFailure ("expected two SSE events, got " <> show other)
                IM.null . mcp_pending_responses <$> readMVar st `shouldReturn` True

        it "ends the stream with -32603 when the continuation fails" $ \(app, auth, st) -> do
            result_var <- newEmptyMVar
            _ <- forkIO $ do
                r <- postJSON app auth (toJSON $ createCallToolRequest 10 "ask-client-then-fail-tool" [])
                putMVar result_var r
            pending_id <- awaitPending st
            let answer = JSONRPCResponse rPC_VERSION (toRequestId pending_id) (object [])
            ack <- postJSON app auth (toJSON answer)
            statusOf ack `shouldBe` 202
            resp <- takeMVar result_var
            case sseMessages resp of
                [_, final] -> case Aeson.fromJSON final of
                    Aeson.Success err -> do
                        errorCode err `shouldBe` iNTERNAL_ERROR
                        errorId err `shouldBe` toRequestId (10 :: Int)
                    Aeson.Error e -> expectationFailure e
                other -> expectationFailure ("expected two SSE events, got " <> show other)
            IM.null . mcp_pending_responses <$> readMVar st `shouldReturn` True

        it "delivers a client error to the waiting request, which ends with -32603" $
            \(app, auth, st) -> do
                result_var <- newEmptyMVar
                _ <- forkIO $ do
                    r <- postJSON app auth (toJSON $ createCallToolRequest 11 "ask-client-tool" [])
                    putMVar result_var r
                pending_id <- awaitPending st
                let client_err = JSONRPCErrorInfo (-1) "User declined" Nothing
                ack <- postJSON app auth (toJSON $ JSONRPCError rPC_VERSION (toRequestId pending_id) client_err)
                statusOf ack `shouldBe` 202
                simpleBody ack `shouldBe` ""
                resp <- takeMVar result_var
                statusOf resp `shouldBe` 200
                case sseMessages resp of
                    [_, final] -> case Aeson.fromJSON final of
                        Aeson.Success (JSONRPCError _ rid (JSONRPCErrorInfo c msg d)) -> do
                            rid `shouldBe` toRequestId (11 :: Int)
                            c `shouldBe` iNTERNAL_ERROR
                            msg `shouldBe` "Client answered elicitation/create with an error: User declined"
                            d `shouldBe` Just (toJSON client_err)
                        Aeson.Error e -> expectationFailure e
                    other -> expectationFailure ("expected two SSE events, got " <> show other)
                IM.null . mcp_pending_responses <$> readMVar st `shouldReturn` True

        it "draws random ids below 2^53 for consecutive server-to-client requests" $
            \(app, auth, st) -> do
                ids <- forM [21, 22, 23] $ \n -> do
                    result_var <- newEmptyMVar
                    _ <- forkIO $
                        postJSON app auth (toJSON $ createCallToolRequest n "ask-client-tool" [])
                            >>= putMVar result_var
                    pending_id <- awaitPending st
                    let answer =
                            JSONRPCResponse
                                rPC_VERSION
                                (toRequestId pending_id)
                                (toJSON ("Ada" :: Text))
                    ack <- postJSON app auth (toJSON answer)
                    statusOf ack `shouldBe` 202
                    resp <- takeMVar result_var
                    -- The id the client saw on the stream is the pending id.
                    case map Aeson.fromJSON (sseMessages resp) of
                        (Aeson.Success (JSONRPCRequest _ rid _ _) : _) ->
                            rid `shouldBe` toRequestId pending_id
                        _ -> expectationFailure "expected a server request on the stream"
                    awaitNoPending st
                    pure (toInteger pending_id)
                forM_ ids $ \i -> i `shouldSatisfy` (\x -> x >= 0 && x < 2 ^ (53 :: Int))
                -- Not a counter: no id follows its predecessor, and they are
                -- not all small (each is below 2^32 with probability 2^-21).
                zipWith (-) (drop 1 ids) ids `shouldSatisfy` all (`notElem` [0, 1])
                ids `shouldSatisfy` any (>= 2 ^ (32 :: Int))

        it "answers a response or error with a wrong id with 400 and keeps the request waiting" $
            \(app, auth, st) -> do
                result_var <- newEmptyMVar
                _ <- forkIO $
                    postJSON app auth (toJSON $ createCallToolRequest 13 "ask-client-tool" [])
                        >>= putMVar result_var
                pending_id <- awaitPending st
                let wrong_ids = filter (/= pending_id) [0, pending_id - 1, pending_id + 1]
                    client_err = JSONRPCErrorInfo (-1) "User declined" Nothing
                    eve = "Eve" :: Text
                forM_ wrong_ids $ \wrong_id -> do
                    let wrong_answers =
                            [ toJSON $
                                JSONRPCResponse rPC_VERSION (toRequestId wrong_id) (toJSON eve)
                            , toJSON $ JSONRPCError rPC_VERSION (toRequestId wrong_id) client_err
                            ]
                    forM_ wrong_answers $ \wrong -> do
                        bad <- postJSON app auth wrong
                        statusOf bad `shouldBe` 400
                        errorCode <$> bodyError bad `shouldReturn` iNVALID_REQUEST
                -- The waiting request is undisturbed: still pending, still open.
                IM.keys . mcp_pending_responses <$> readMVar st `shouldReturn` [pending_id]
                tryReadMVar result_var >>= \r -> fmap statusOf r `shouldBe` Nothing
                let ada = "Ada" :: Text
                    answer = JSONRPCResponse rPC_VERSION (toRequestId pending_id) (toJSON ada)
                ack <- postJSON app auth (toJSON answer)
                statusOf ack `shouldBe` 202
                resp <- takeMVar result_var
                case map Aeson.fromJSON (sseMessages resp) of
                    [_, Aeson.Success (JSONRPCResponse _ rid res)] -> do
                        rid `shouldBe` toRequestId (13 :: Int)
                        Aeson.fromJSON res `shouldBe` Aeson.Success (toolTextResult ["Ada"])
                    _ -> expectationFailure "expected the server request and a response"

        it "removes the pending entry when the waiting request is abandoned" $ \(app, auth, st) -> do
            tid <- forkIO $ do
                _ <- postJSON app auth (toJSON $ createCallToolRequest 12 "ask-client-tool" [])
                pure ()
            _ <- awaitPending st
            -- The client goes away: the thread serving its stream is killed.
            killThread tid
            awaitNoPending st

    describe "malformed POST bodies" $ do
        it "answers a body that is not JSON with 400 and -32700" $ \(app, auth, _) -> do
            resp <- send app HTTP.methodPost "/mcp" (jsonHeaders <> auth) "{not json"
            statusOf resp `shouldBe` 400
            headerOf "Content-Type" resp `shouldBe` Just "application/json"
            err <- bodyError resp
            errorCode err `shouldBe` pARSE_ERROR
            errorId err `shouldBe` RequestId Aeson.Null

        it "answers an empty body with 400 and -32700" $ \(app, auth, _) -> do
            resp <- send app HTTP.methodPost "/mcp" (jsonHeaders <> auth) ""
            statusOf resp `shouldBe` 400
            errorCode <$> bodyError resp `shouldReturn` pARSE_ERROR

        it "answers JSON that is not a JSON-RPC message with 400 and -32600" $ \(app, auth, _) -> do
            forM_ [object ["foo" .= (1 :: Int)], toJSON [createPingRequest]] $ \v -> do
                resp <- postJSON app auth v
                statusOf resp `shouldBe` 400
                errorCode <$> bodyError resp `shouldReturn` iNVALID_REQUEST

        it "answers a request with a wrong jsonrpc version with 400 and -32600" $ \(app, auth, _) -> do
            let req =
                    object
                        ["jsonrpc" .= ("1.0" :: Text), "id" .= (3 :: Int), "method" .= ("ping" :: Text)]
            resp <- postJSON app auth req
            statusOf resp `shouldBe` 400
            err <- bodyError resp
            errorCode err `shouldBe` iNVALID_REQUEST
            errorId err `shouldBe` toRequestId (3 :: Int)

        it "answers a request with an object id with 400 and -32600" $ \(app, auth, _) -> do
            let req =
                    object
                        ["jsonrpc" .= ("2.0" :: Text), "id" .= object [], "method" .= ("ping" :: Text)]
            resp <- postJSON app auth req
            statusOf resp `shouldBe` 400
            errorCode <$> bodyError resp `shouldReturn` iNVALID_REQUEST

        it "answers a wrong Content-Type with 415" $ \(app, auth, _) -> do
            let hdrs = ("Content-Type", "text/plain") : auth
            resp <- send app HTTP.methodPost "/mcp" hdrs (encode createPingRequest)
            statusOf resp `shouldBe` 415

        it "answers a missing Content-Type with 415" $ \(app, auth, _) -> do
            resp <- send app HTTP.methodPost "/mcp" auth (encode createPingRequest)
            statusOf resp `shouldBe` 415

        it "matches Content-Type case-insensitively, with parameters" $ \(app, auth, _) -> do
            let hdrs = [("Content-Type", "Application/JSON; Charset=UTF-8")]
            resp <- send app HTTP.methodPost "/mcp" (hdrs <> auth) (encode createPingRequest)
            statusOf resp `shouldBe` 200

        it "accepts application/json with parameters" $ \(app, auth, _) -> do
            let hdrs = [("Content-Type", "application/json; charset=utf-8")]
            resp <- send app HTTP.methodPost "/mcp" (hdrs <> auth) (encode createPingRequest)
            statusOf resp `shouldBe` 200

    describe "other methods and paths" $ do
        it "answers GET with 405 and Allow: POST" $ \(app, auth, _) -> do
            resp <- send app HTTP.methodGet "/mcp" (("Accept", "text/event-stream") : auth) ""
            statusOf resp `shouldBe` 405
            headerOf "Allow" resp `shouldBe` Just "POST"

        it "answers HEAD, DELETE, PUT and PATCH with 405 and Allow: POST" $ \(app, auth, _) ->
            forM_ [HTTP.methodHead, HTTP.methodDelete, HTTP.methodPut, HTTP.methodPatch] $ \m -> do
                resp <- send app m "/mcp" (jsonHeaders <> auth) ""
                statusOf resp `shouldBe` 405
                headerOf "Allow" resp `shouldBe` Just "POST"

        it "does not read the body of a request it rejects with 405 or 415" $ \(app, auth, _) -> do
            forM_
                [ (HTTP.methodGet, jsonHeaders, 405)
                , (HTTP.methodPost, [("Content-Type", "text/plain")], 415)
                ]
                $ \(m, hdrs, expected) -> do
                    (resp, body_read) <- sendTrackingBody app m (hdrs <> auth)
                    statusOf resp `shouldBe` expected
                    body_read `shouldBe` False

        it "reads the body of a request that passes the header checks" $ \(app, auth, _) -> do
            (resp, body_read) <- sendTrackingBody app HTTP.methodPost (jsonHeaders <> auth)
            statusOf resp `shouldBe` 200
            body_read `shouldBe` True

        it "answers a path below /mcp with 404" $ \(app, auth, _) -> do
            resp <- send app HTTP.methodPost "/mcp/other" (jsonHeaders <> auth) (encode createPingRequest)
            statusOf resp `shouldBe` 404

-- | Behaviour that only the authenticated transport has.
authOnlySpec :: Spec
authOnlySpec = describe "authenticated HTTP transport, unauthenticated requests" $
    around (withTransport authTransport) $ do
        it "answers every method with 401 before looking at method or body" $ \(app, _, st) -> do
            hook_calls <- newIORef (0 :: Int)
            let count_call = modifyIORef hook_calls (+ 1)
            modifyMVar_ st $ \s ->
                pure
                    s
                        { mcp_handler_init = Just (\_ h -> count_call >> pure h)
                        , mcp_handler_finalize = Just (\h -> count_call >> pure h)
                        }
            let bodies =
                    [ ([("Content-Type", "text/plain")], "garbage")
                    , (jsonHeaders, encode createInitializeRequest)
                    ]
            forM_ [HTTP.methodPost, HTTP.methodPut, HTTP.methodDelete, HTTP.methodPatch] $ \m ->
                forM_ bodies $ \(hdrs, body) -> do
                    (resp, body_read) <- sendTrackingBodyTo app m "/mcp" hdrs body
                    statusOf resp `shouldBe` 401
                    simpleBody resp
                        `shouldBe` encode (object ["error" .= ("Authentication error" :: Text)])
                    body_read `shouldBe` False
            -- Nothing reached the server: no initialize, no client
            -- capabilities, no pending request, no handler hook ran.
            st_after <- readMVar st
            mcp_server_initialized st_after `shouldBe` False
            mcp_client_capabilities st_after `shouldBe` Nothing
            IM.null (mcp_pending_responses st_after) `shouldBe` True
            readIORef hook_calls `shouldReturn` 0

        it "answers an unauthenticated request to a path below /mcp with 404, not 401" $
            \(app, _, _) ->
                forM_ [HTTP.methodPost, HTTP.methodGet] $ \m -> do
                    resp <- send app m "/mcp/other" jsonHeaders (encode createPingRequest)
                    statusOf resp `shouldBe` 404

        it "answers HEAD with 401, not 405" $ \(app, _, _) -> do
            resp <- send app HTTP.methodHead "/mcp" [] ""
            statusOf resp `shouldBe` 401

        it "leaves the server state untouched for an unauthenticated initialize" $ \(app, auth, st) -> do
            init_calls <- newIORef (0 :: Int)
            modifyMVar_ st $ \s ->
                pure s{mcp_handler_init = Just (\_ h -> modifyIORef init_calls (+ 1) >> pure h)}
            resp <- postJSON app [] (toJSON createInitializeRequest)
            statusOf resp `shouldBe` 401
            mcp_server_initialized <$> readMVar st `shouldReturn` False
            readIORef init_calls `shouldReturn` 0
            -- The same request, authenticated, does initialize.
            ok <- postJSON app auth (toJSON createInitializeRequest)
            statusOf ok `shouldBe` 200
            mcp_server_initialized <$> readMVar st `shouldReturn` True
            readIORef init_calls `shouldReturn` 1

        it "answers GET with 401 and the plain-text body, not 405" $ \(app, _, _) -> do
            resp <- send app HTTP.methodGet "/mcp" [] ""
            statusOf resp `shouldBe` 401
            simpleBody resp `shouldBe` "Authentication error"

        it "answers an invalid token with 401" $ \(app, _, _) -> do
            resp <- postJSON app [("Authorization", "Bearer not-a-token")] (toJSON createPingRequest)
            statusOf resp `shouldBe` 401

-- | The HTTP transports do not gate requests on a process-wide @initialize@.
lifecycleSpec :: Spec
lifecycleSpec = describe "lifecycle on HTTP" $ do
    forM_ [authTransport, simpleTransport] $ \t ->
        describe (transport_name t) $ around (withTransport t) $ do
            it "processes a request on a fresh server without a prior initialize" $ \(app, auth, st) -> do
                resp <- postJSON app auth (toJSON $ createListToolsRequest 1)
                statusOf resp `shouldBe` 200
                case sseMessages resp of
                    [v] | Aeson.Success (JSONRPCResponse _ rid _) <- Aeson.fromJSON v ->
                        rid `shouldBe` toRequestId (1 :: Int)
                    other -> expectationFailure ("expected a response, got " <> show other)
                mcp_server_initialized <$> readMVar st `shouldReturn` False

            it "keeps serving after a restart without anyone re-initializing" $ \(app, auth, st) -> do
                -- Before the restart, a client initializes.
                _ <- postJSON app auth (toJSON createInitializeRequest)
                mcp_server_initialized <$> readMVar st `shouldReturn` True
                -- A restart: the process comes back with fresh state, the
                -- client goes on without sending initialize again.
                st' <- newState
                (app', auth') <- transport_app t st'
                let add_args = [("arg1", toJSON (2 :: Int)), ("arg2", toJSON (3 :: Int))]
                resp <- postJSON app' auth' (toJSON $ createCallToolRequest 2 "addition-tool" add_args)
                statusOf resp `shouldBe` 200
                case sseMessages resp of
                    [v] | Aeson.Success (JSONRPCResponse _ _ res) <- Aeson.fromJSON v ->
                        case Aeson.fromJSON res of
                            Aeson.Success (CallToolResult{structuredContent = sc}) ->
                                sc `shouldBe` Just (Map.fromList [("result", toJSON (5 :: Int))])
                            Aeson.Error e -> expectationFailure e
                    other -> expectationFailure ("expected a response, got " <> show other)

    describe "authenticated HTTP transport, interleaved clients" $
        around (withTransport authTransport) $
            it "serves two clients, only one of which initialized, each as itself" $ \(app, auth_a, st) -> do
                -- The authenticated app was built with its own key; mint a
                -- second client's token against an app sharing the state.
                key <- AuthServer.generateKey
                let jwt_cfg = AuthServer.defaultJWTSettings key
                    ctx = AuthServer.defaultCookieSettings :. jwt_cfg :. EmptyContext
                    app_b = serveWithContext (Proxy @MCPAPI) ctx (mcpAPI st)
                auth_b <- authHeaders jwt_cfg "client-b"
                init_a <- postJSON app auth_a (toJSON createInitializeRequest)
                statusOf init_a `shouldBe` 200
                accepted <- postJSON app auth_a (toJSON createInitializedNotification)
                statusOf accepted `shouldBe` 202
                -- Client B never initializes, A and B alternate.
                let clients =
                        [ (app_b, auth_b, "client-b")
                        , (app, auth_a, "conformance-user")
                        , (app_b, auth_b, "client-b")
                        ]
                forM_ clients $
                    \(app_x, auth_x, expected :: Text) -> do
                        resp <- postJSON app_x auth_x (toJSON $ createCallToolRequest 3 "current-user-tool" [])
                        case sseMessages resp of
                            [v] | Aeson.Success (JSONRPCResponse _ _ res) <- Aeson.fromJSON v ->
                                case Aeson.fromJSON res of
                                    Aeson.Success (CallToolResult{structuredContent = sc}) ->
                                        sc `shouldBe` Just (Map.fromList [("result", toJSON expected)])
                                    Aeson.Error e -> expectationFailure e
                            other -> expectationFailure ("expected a response, got " <> show other)
                -- A's initialize set the process-wide flag, which no request
                -- depended on.
                mcp_server_initialized <$> readMVar st `shouldReturn` True

-- | The @Origin@ policy ('mcp_origin_policy').
originSpec :: Spec
originSpec = describe "Origin validation" $ do
    forM_ [authTransport, simpleTransport] $ \t ->
        describe (transport_name t) $ do
            describe "by default" $ around (withTransport t) $ do
                it "refuses any Origin, the loopback one included" $ \(app, auth, st) -> do
                    forM_ ["https://evil.example", "http://localhost:3000", "null"] $ \o -> do
                        resp <- postJSON app (("Origin", o) : auth) (toJSON createInitializeRequest)
                        statusOf resp `shouldBe` 403
                    mcp_server_initialized <$> readMVar st `shouldReturn` False
                it "lets a request without Origin through" $ \(app, auth, _) -> do
                    resp <- postJSON app auth (toJSON createPingRequest)
                    statusOf resp `shouldBe` 200

            describe "OriginAllowAny" $ around (withPolicy OriginAllowAny t) $
                it "lets any Origin through" $ \(app, auth, _) -> do
                    let hdrs = ("Origin", "https://evil.example") : auth
                    resp <- postJSON app hdrs (toJSON createPingRequest)
                    statusOf resp `shouldBe` 200

            describe "OriginAllow loopbackOrigin" $ around (withPolicy (OriginAllow loopbackOrigin) t) $ do
                it "accepts loopback origins" $ \(app, auth, _) ->
                    forM_ ["http://localhost", "http://localhost:5173", "https://127.0.0.1:8443", "http://[::1]:80"] $ \o -> do
                        resp <- postJSON app (("Origin", o) : auth) (toJSON createPingRequest)
                        statusOf resp `shouldBe` 200
                it "refuses other origins" $ \(app, auth, _) ->
                    forM_ ["http://localhost.evil.example", "http://evil.example", "http://localhost:80x", "file://localhost", "null"] $ \o -> do
                        resp <- postJSON app (("Origin", o) : auth) (toJSON createPingRequest)
                        statusOf resp `shouldBe` 403
                it "refuses a request whose second Origin is not accepted" $ \(app, auth, _) -> do
                    resp <- postJSON app ([("Origin", "http://localhost"), ("Origin", "http://evil.example")] <> auth) (toJSON createPingRequest)
                    statusOf resp `shouldBe` 403

            describe "with a validator" $ around (withOriginTransport t) $ do
                it "processes a request from an accepted Origin" $ \(app, auth, _) -> do
                    resp <- postJSON app (("Origin", "https://app.example") : auth) (toJSON createPingRequest)
                    statusOf resp `shouldBe` 200

                it "answers a request from a rejected Origin with 403 and does not process it" $
                    \(app, auth, st) -> do
                        let hdrs = ("Origin", "https://evil.example") : auth
                        resp <- postJSON app hdrs (toJSON createInitializeRequest)
                        statusOf resp `shouldBe` 403
                        simpleBody resp `shouldBe` ""
                        mcp_server_initialized <$> readMVar st `shouldReturn` False

                it "rejects an Origin that is not UTF-8" $ \(app, auth, _) -> do
                    resp <- postJSON app (("Origin", "\xff\xfe") : auth) (toJSON createPingRequest)
                    statusOf resp `shouldBe` 403

                it "lets a request without Origin through" $ \(app, auth, _) -> do
                    resp <- postJSON app auth (toJSON createPingRequest)
                    statusOf resp `shouldBe` 200

                it "rejects a bad Origin without reading the body" $ \(app, auth, _) -> do
                    let hdrs = ("Origin", "https://evil.example") : jsonHeaders <> auth
                    (resp, body_read) <- sendTrackingBody app HTTP.methodPost hdrs
                    statusOf resp `shouldBe` 403
                    body_read `shouldBe` False

                it "checks Origin before the method" $ \(app, auth, _) -> do
                    resp <- send app HTTP.methodGet "/mcp" (("Origin", "https://evil.example") : auth) ""
                    statusOf resp `shouldBe` 403

    describe "authenticated HTTP transport with a validator" $
        around (withOriginTransport authTransport) $
            it "answers an unauthenticated request from a rejected Origin with 401" $ \(app, _, _) -> do
                resp <- postJSON app [("Origin", "https://evil.example")] (toJSON createPingRequest)
                statusOf resp `shouldBe` 401
  where
    withOriginTransport t k = do
        st <- newState
        modifyMVar_ st $ \s -> pure s{mcp_origin_policy = OriginAllow (== "https://app.example")}
        (app, auth) <- transport_app t st
        k (app, auth, st)
    withPolicy policy t k = do
        st <- newState
        modifyMVar_ st $ \s -> pure s{mcp_origin_policy = policy}
        (app, auth) <- transport_app t st
        k (app, auth, st)
