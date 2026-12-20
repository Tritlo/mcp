{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module:      MCP.RequestContextSpec
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Tests for the per-request context ('getRequestContext'): what a tool handler
sees on the authenticated HTTP transport, the simple HTTP transport and the
stdio transport, and that the context (and the current user) are cleared
after the request, also when the handler fails.
-}
module MCP.RequestContextSpec (
    requestContextSpec,

    -- * Shared with other tests
    Observation,
    observe,
    stdioState,
    httpState,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM_)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Lazy (lift, runStateT)
import Data.Aeson (object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BS
import Data.IORef
import Data.List (isInfixOf)
import Data.Map qualified as Map
import Data.Text (Text)
import MCP.HTTPConformance (
    Transport (..),
    authTransport,
    awaitPending,
    errorCode,
    jsonHeaders,
    postJSON,
    sseError,
    sseMessages,
    simpleTransport,
    statusOf,
 )
import MCP.Server
import MCP.StdioIntegration (recvError, recvResponse, sendMsg, withStdioServerState)
import MCP.TestServer (TestUser (..), initializeTestState, processHandlers)
import MCP.TestUtils (
    createCallToolRequest,
    createInitializeRequest,
    createInitializedNotification,
    toRequestId,
 )
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Application)
import Test.Hspec

-- ---------------------------------------------------------------------------
-- Server state that records what handlers see
-- ---------------------------------------------------------------------------

-- | The current user and the request context, as a handler saw them.
type Observation = (Maybe TestUser, Maybe RequestContext)

-- | Record what the running handler sees.
observe :: IORef [Observation] -> MCPServerT ()
observe seen = do
    user <- getCurrentUser
    ctx <- getRequestContext
    liftIO $ modifyIORef seen (++ [(user, ctx)])

{- | The test server's handlers plus tools that record the current user and
request context: directly, before failing in three ways, and in the
continuation of a 'ProcessClientInput'.
-}
contextHandlers :: IORef [Observation] -> ProcessHandlers
contextHandlers seen = processHandlers{callToolHandler = Just call_tool}
  where
    call_tool tool_params@(CallToolParams t_name _) = case t_name of
        "context-tool" -> do
            observe seen
            pure $ ProcessSuccess $ toolTextResult ["ok"]
        "context-error-tool" -> do
            observe seen
            throwError "handler failed"
        "context-rpc-error-tool" -> do
            observe seen
            pure $ ProcessRPCError iNVALID_PARAMS "rejected"
        "context-exception-tool" -> do
            observe seen
            liftIO $ throwIO (userError "handler threw")
        "context-ask-tool" ->
            pure $
                ProcessClientInput "elicitation/create" (object ["message" .= ("name?" :: Text)]) $
                    \_ -> do
                        observe seen
                        pure $ ProcessSuccess $ toolTextResult ["ok"]
        _ -> case callToolHandler processHandlers of
            Just h -> h tool_params
            Nothing -> pure $ ProcessRPCError iNVALID_PARAMS "no tools/call"

testCapabilities :: ServerCapabilities
testCapabilities =
    ServerCapabilities Nothing Nothing Nothing (Just (ToolsCapability Nothing)) Nothing Nothing $
        Nothing

-- | A server state over the given handlers.
stateWith :: ProcessHandlers -> MCPServerState
stateWith =
    initMCPServerState
        initializeTestState
        Nothing
        Nothing
        testCapabilities
        (Implementation "context-server" "1.0.0" Nothing)
        Nothing

-- | A fresh HTTP server state over the given handlers.
httpState :: ProcessHandlers -> IO (MVar MCPServerState)
httpState = newMVar . stateWith

-- | A stdio server state over the given handlers.
stdioState :: ProcessHandlers -> MCPServerState
stdioState = stateWith

-- ---------------------------------------------------------------------------
-- Specs
-- ---------------------------------------------------------------------------

requestContextSpec :: Spec
requestContextSpec = describe "Per-request context" $ do
    forM_ [authTransport, simpleTransport] httpSpec
    stdioSpec
    directSpec
    redactionSpec

-- | The user an authenticated test request carries (see 'authTransport').
expectedUser :: Transport -> Maybe TestUser
expectedUser t
    | transport_name t == transport_name authTransport =
        Just (TestUser "conformance-user" "Test User" "test@example.com")
    | otherwise = Nothing

withContextTransport ::
    Transport ->
    ((Application, [HTTP.Header], MVar MCPServerState, IORef [Observation]) -> IO a) ->
    IO a
withContextTransport t k = do
    seen <- newIORef []
    st <- httpState (contextHandlers seen)
    (app, auth) <- transport_app t st
    k (app, auth, st, seen)

-- | Neither the current user nor the request context is left in the state.
shouldBeCleared :: MVar MCPServerState -> Expectation
shouldBeCleared st = do
    s <- readMVar st
    mcp_request_context s `shouldBe` Nothing
    mcp_current_user s `shouldBe` Nothing

versionHeader :: HTTP.Header
versionHeader = ("MCP-Protocol-Version", "2025-06-18")

httpSpec :: Transport -> Spec
httpSpec t = describe (transport_name t) $ around (withContextTransport t) $ do
    it "gives a tool handler the request's headers and protocol version" $ \(app, auth, st, seen) -> do
        resp <- postJSON app (auth <> [versionHeader]) (callTool 1 "context-tool")
        statusOf resp `shouldBe` 200
        let expected =
                RequestContext
                    { request_era = LegacyEra
                    , request_protocol_version = Just "2025-06-18"
                    , request_client_capabilities = Nothing
                    , request_client_capabilities_raw = Nothing
                    , request_log_level = Nothing
                    , request_http_headers = Just (jsonHeaders <> auth <> [versionHeader])
                    }
        readIORef seen `shouldReturn` [(expectedUser t, Just expected)]
        shouldBeCleared st

    it "has no protocol version when the header is absent" $ \(app, auth, _, seen) -> do
        _ <- postJSON app auth (callTool 1 "context-tool")
        obs <- readIORef seen
        fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just Nothing]
        fmap (fmap request_http_headers . snd) obs `shouldBe` [Just (Just (jsonHeaders <> auth))]

    it "does not report the capabilities some client sent with initialize" $ \(app, auth, st, seen) -> do
        _ <- postJSON app auth (toJSON createInitializeRequest)
        -- initialize records them process-wide ...
        (mcp_client_capabilities <$> readMVar st) `shouldNotReturn` Nothing
        _ <- postJSON app auth (callTool 2 "context-tool")
        -- ... but they are not this request's.
        obs <- readIORef seen
        fmap (fmap request_client_capabilities . snd) obs `shouldBe` [Just Nothing]
        fmap (fmap request_client_capabilities_raw . snd) obs `shouldBe` [Just Nothing]

    it "clears the context after a handler error" $ \(app, auth, st, seen) -> do
        resp <- postJSON app auth (callTool 3 "context-error-tool")
        errorCode <$> sseError resp `shouldReturn` iNTERNAL_ERROR
        length <$> readIORef seen `shouldReturn` 1
        shouldBeCleared st

    it "clears the context after a JSON-RPC error" $ \(app, auth, st, seen) -> do
        resp <- postJSON app auth (callTool 3 "context-rpc-error-tool")
        errorCode <$> sseError resp `shouldReturn` iNVALID_PARAMS
        length <$> readIORef seen `shouldReturn` 1
        shouldBeCleared st

    it "clears the context after a handler exception" $ \(app, auth, st, seen) -> do
        r <- try (postJSON app auth (callTool 4 "context-exception-tool"))
        case r of
            Left (_ :: SomeException) -> pure ()
            Right resp -> statusOf resp `shouldNotBe` 200
        length <$> readIORef seen `shouldReturn` 1
        shouldBeCleared st

    it "sets the original request's context in a ProcessClientInput continuation" $
        \(app, auth, st, seen) -> do
            result_var <- newEmptyMVar
            _ <- forkIO $ do
                r <- postJSON app (auth <> [versionHeader]) (callTool 5 "context-ask-tool")
                putMVar result_var r
            pending_id <- awaitPending st
            -- Between the two halves of the request nothing is set.
            shouldBeCleared st
            -- The answer comes without the version header.
            let answer = JSONRPCResponse rPC_VERSION (toRequestId pending_id) (toJSON ("Ada" :: Text))
            ack <- postJSON app auth (toJSON answer)
            statusOf ack `shouldBe` 202
            resp <- takeMVar result_var
            length (sseMessages resp) `shouldBe` 2
            obs <- readIORef seen
            fmap fst obs `shouldBe` [expectedUser t]
            fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just (Just "2025-06-18")]
            fmap (fmap request_http_headers . snd) obs
                `shouldBe` [Just (Just (jsonHeaders <> auth <> [versionHeader]))]
            shouldBeCleared st

    it "leaves nothing set when the client answers a ProcessClientInput with an error" $
        \(app, auth, st, seen) -> do
            result_var <- newEmptyMVar
            _ <- forkIO $ do
                r <- postJSON app (auth <> [versionHeader]) (callTool 6 "context-ask-tool")
                putMVar result_var r
            pending_id <- awaitPending st
            let client_err = JSONRPCErrorInfo (-1) "declined" Nothing
            ack <- postJSON app auth (toJSON (JSONRPCError rPC_VERSION (toRequestId pending_id) client_err))
            statusOf ack `shouldBe` 202
            resp <- takeMVar result_var
            errorCode <$> lastError resp `shouldReturn` iNTERNAL_ERROR
            -- The continuation did not run.
            readIORef seen `shouldReturn` []
            shouldBeCleared st
            -- The next request gets its own, fresh context.
            _ <- postJSON app auth (callTool 7 "context-tool")
            obs <- readIORef seen
            fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just Nothing]
            shouldBeCleared st
  where
    lastError resp = case reverse (sseMessages resp) of
        (v : _) | Aeson.Success e <- Aeson.fromJSON v -> pure e
        other -> fail ("expected a final JSON-RPC error, got " <> show other)

-- | The context on the stdio transport.
stdioSpec :: Spec
stdioSpec = describe "stdio transport" $ do
    it "gives a tool handler the protocol version and capabilities of initialize" $ do
        seen <- newIORef []
        withStdioServerState (stdioState (contextHandlers seen)) $ \(h_read, h_write) -> do
            initializeRaw h_read h_write
            sendMsg h_write (callTool 2 "context-tool")
            _ <- recvResponse h_read
            let expected =
                    RequestContext
                        { request_era = LegacyEra
                        , request_protocol_version = Just pROTOCOL_VERSION
                        , request_client_capabilities =
                            Just $
                                ClientCapabilities
                                    Nothing
                                    Nothing
                                    (Just ElicitationCapability)
                                    Nothing
                                    (Just (Map.singleton "io.modelcontextprotocol/tasks" emptyObj))
                        , request_client_capabilities_raw = Just rawClientCaps
                        , request_log_level = Nothing
                        , request_http_headers = Nothing
                        }
            readIORef seen `shouldReturn` [(Nothing, Just expected)]

    it "sets the context in a ProcessClientInput continuation" $ do
        seen <- newIORef []
        withStdioServerState (stdioState (contextHandlers seen)) $ \(h_read, h_write) -> do
            initializeRaw h_read h_write
            sendMsg h_write (callTool 3 "context-ask-tool")
            JSONRPCRequest _ server_req_id _ _ <- recvRequest h_read
            sendMsg h_write (JSONRPCResponse rPC_VERSION server_req_id (toJSON ("Ada" :: Text)))
            _ <- recvResponse h_read
            obs <- readIORef seen
            fmap (fmap request_client_capabilities_raw . snd) obs
                `shouldBe` [Just (Just rawClientCaps)]

    it "sets a fresh context for the request after a handler error" $ do
        seen <- newIORef []
        withStdioServerState (stdioState (contextHandlers seen)) $ \(h_read, h_write) -> do
            initializeRaw h_read h_write
            sendMsg h_write (callTool 4 "context-error-tool")
            JSONRPCError _ _ err <- recvError h_read
            code err `shouldBe` iNTERNAL_ERROR
            sendMsg h_write (callTool 5 "context-tool")
            _ <- recvResponse h_read
            obs <- readIORef seen
            length obs `shouldBe` 2
            fmap (fmap request_protocol_version . snd) obs
                `shouldBe` replicate 2 (Just (Just pROTOCOL_VERSION))
  where
    -- An initialize request as a 2026-era client (Claude Code) words its
    -- capabilities; the server answers with its own version.
    initializeRaw h_read h_write = do
        sendMsg h_write $
            object
                [ "jsonrpc" .= ("2.0" :: Text)
                , "id" .= (1 :: Int)
                , "method" .= ("initialize" :: Text)
                , "params"
                    .= object
                        [ "protocolVersion" .= ("2025-11-25" :: Text)
                        , "capabilities" .= rawClientCaps
                        , "clientInfo"
                            .= object ["name" .= ("client" :: Text), "version" .= ("1" :: Text)]
                        ]
                ]
        _ <- recvResponse h_read
        sendMsg h_write (toJSON createInitializedNotification)
    recvRequest h = do
        line <- BS.hGetLine h
        case Aeson.eitherDecodeStrict' line of
            Right req -> pure req
            Left err -> fail ("expected a server-to-client request: " <> err)

emptyObj :: Aeson.Value
emptyObj = object []

-- | A @tools/call@ request for a tool without arguments.
callTool :: Int -> Text -> Aeson.Value
callTool req_id t_name = toJSON $ createCallToolRequest req_id t_name []

rawClientCaps :: Aeson.Value
rawClientCaps =
    object
        [ "elicitation" .= object ["form" .= object [], "url" .= object []]
        , "extensions" .= object ["io.modelcontextprotocol/tasks" .= object []]
        ]

-- | 'withRequestContext' used directly with 'processMethod'.
directSpec :: Spec
directSpec = describe "withRequestContext" $ do
    let ctx = legacyRequestContext{request_protocol_version = Just "2025-06-18"}
        call t_name = processMethod True "tools/call" (object ["name" .= (t_name :: Text)])
        contextState = stateWith . contextHandlers
    it "sets the context for the handler and clears it afterwards" $ do
        seen <- newIORef []
        (_, st) <- runStateT (withRequestContext ctx (call "context-tool")) (contextState seen)
        fmap snd <$> readIORef seen `shouldReturn` [Just ctx]
        mcp_request_context st `shouldBe` Nothing

    it "clears the context when the handler fails" $ do
        seen <- newIORef []
        (res, st) <-
            runStateT (withRequestContext ctx (call "context-error-tool")) (contextState seen)
        case res of
            ProcessServerError _ -> pure ()
            _ -> expectationFailure "expected a server error"
        fmap snd <$> readIORef seen `shouldReturn` [Just ctx]
        mcp_request_context st `shouldBe` Nothing

    it "restores the outer context when nested inside a handler" $ do
        seen <- newIORef []
        let inner = legacyRequestContext{request_protocol_version = Just "inner"}
            nesting =
                processHandlers
                    { callToolHandler = Just $ \(CallToolParams t_name _) -> case t_name of
                        "nesting-tool" -> do
                            observe seen
                            _ <- lift $ withRequestContext inner (call "context-tool")
                            observe seen
                            pure $ ProcessSuccess $ toolTextResult ["ok"]
                        _ -> do
                            observe seen
                            pure $ ProcessSuccess $ toolTextResult ["ok"]
                    }
        (_, st) <- runStateT (withRequestContext ctx (call "nesting-tool")) (stateWith nesting)
        fmap snd <$> readIORef seen `shouldReturn` [Just ctx, Just inner, Just ctx]
        mcp_request_context st `shouldBe` Nothing

    it "restores the outer context after a failing nested call" $ do
        seen <- newIORef []
        let inner = legacyRequestContext{request_protocol_version = Just "inner"}
            outer_st = (contextState seen){mcp_request_context = Just ctx}
        (res, st) <- runStateT (withRequestContext inner (call "context-error-tool")) outer_st
        case res of
            ProcessServerError _ -> pure ()
            _ -> expectationFailure "expected a server error"
        fmap snd <$> readIORef seen `shouldReturn` [Just inner]
        mcp_request_context st `shouldBe` Just ctx

    it "is Nothing when processMethod is called without a context" $ do
        seen <- newIORef []
        _ <- runStateT (call "context-tool") (contextState seen)
        fmap snd <$> readIORef seen `shouldReturn` [Nothing]

-- | Credentials in the headers do not show up in @show ctx@.
redactionSpec :: Spec
redactionSpec = describe "redaction of credential headers" $ do
    let hdrs :: [HTTP.Header]
        hdrs =
            [ ("Content-Type", "application/json")
            , ("Authorization", "Bearer secret-bearer")
            , ("proxy-authorization", "Basic secret-proxy")
            , ("COOKIE", "session=secret-cookie")
            , ("X-Api-Key", "secret-api-key")
            , ("X-Session-Token", "secret-session")
            , ("x-client-secret", "secret-client")
            , ("X-Auth", "secret-x-auth")
            , ("Authentication", "secret-authentication")
            , ("apikey", "secret-apikey")
            , ("X-Forwarded-Authorization", "Bearer secret-forwarded")
            , ("X-Session-Id", "secret-session-id")
            , ("Accept", "application/json, text/event-stream")
            , ("MCP-Protocol-Version", "2025-06-18")
            ]
        ctx = legacyRequestContext{request_http_headers = Just hdrs}

    it "redactCredentialHeaders replaces credential values, case-insensitively" $
        redactCredentialHeaders hdrs
            `shouldBe` [ ("Content-Type", "application/json")
                       , ("Authorization", "<redacted>")
                       , ("proxy-authorization", "<redacted>")
                       , ("COOKIE", "<redacted>")
                       , ("X-Api-Key", "<redacted>")
                       , ("X-Session-Token", "<redacted>")
                       , ("x-client-secret", "<redacted>")
                       , ("X-Auth", "<redacted>")
                       , ("Authentication", "<redacted>")
                       , ("apikey", "<redacted>")
                       , ("X-Forwarded-Authorization", "<redacted>")
                       , ("X-Session-Id", "<redacted>")
                       , ("Accept", "application/json, text/event-stream")
                       , ("MCP-Protocol-Version", "2025-06-18")
                       ]

    it "show does not contain any credential" $ do
        let shown = show ctx
        let secrets =
                [ "secret-bearer"
                , "secret-proxy"
                , "secret-cookie"
                , "secret-api-key"
                , "secret-session"
                , "secret-client"
                , "secret-x-auth"
                , "secret-authentication"
                , "secret-apikey"
                , "secret-forwarded"
                , "secret-session-id"
                ]
        filter (`isInfixOf` shown) secrets `shouldBe` []
        "<redacted>" `isInfixOf` shown `shouldBe` True
        -- Harmless headers stay readable.
        "2025-06-18" `isInfixOf` shown `shouldBe` True
        "application/json, text/event-stream" `isInfixOf` shown `shouldBe` True

    it "keeps the real values readable through the field" $
        request_http_headers ctx `shouldBe` Just hdrs

    it "redacts the bearer token a handler sees on the authenticated transport" $ do
        seen <- newIORef []
        st <- httpState (contextHandlers seen)
        (app, auth) <- transport_app authTransport st
        _ <- postJSON app auth (callTool 1 "context-tool")
        obs <- readIORef seen
        case obs of
            [(_, Just c)] -> do
                let token = maybe "" BS.unpack (lookup "Authorization" auth)
                token `shouldStartWith` "Bearer "
                (request_http_headers c >>= lookup "Authorization") `shouldBe` lookup "Authorization" auth
                token `isInfixOf` show c `shouldBe` False
            other -> expectationFailure ("expected one observation, got " <> show other)
