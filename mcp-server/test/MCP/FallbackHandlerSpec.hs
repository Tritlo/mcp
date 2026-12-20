{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module:      MCP.FallbackHandlerSpec
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Tests for the catch-all handler ('fallbackHandler'): serving a method the
library does not know on the authenticated HTTP transport, the simple HTTP
transport and the stdio transport; declining; answering with a JSON-RPC
error; reading the current user and the request context; the
initialization gate on stdio; and not shadowing built-in methods.
-}
module MCP.FallbackHandlerSpec (fallbackHandlerSpec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Data.IntMap qualified as IM
import Control.Monad (forM_)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Lazy (evalStateT)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.IORef
import Data.Text (Text)
import MCP.HTTPConformance (
    Transport (..),
    authTransport,
    awaitPending,
    errorCode,
    errorId,
    jsonHeaders,
    postJSON,
    sseError,
    sseMessages,
    simpleTransport,
    statusOf,
 )
import MCP.RequestContextSpec (Observation, httpState, observe, stdioState)
import MCP.Server
import Data.ByteString.Char8 qualified as BS
import MCP.StdioIntegration (initializeServer, recvError, recvResponse, sendMsg, withStdioServerState)
import MCP.TestServer (TestUser (..), processHandlers)
import MCP.TestUtils (createListToolsRequest, createPingRequest, toRequestId)
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Application)
import Test.Hspec

-- ---------------------------------------------------------------------------
-- The catch-all handler under test
-- ---------------------------------------------------------------------------

-- | What the catch-all was called with, and what handlers saw.
data Recorder = Recorder
    { rec_calls :: IORef [(Text, Value)]
    , rec_seen :: IORef [Observation]
    }

newRecorder :: IO Recorder
newRecorder = Recorder <$> newIORef [] <*> newIORef []

{- | A catch-all that serves a few made-up extension methods, answers
@resources/subscribe@ (which the test server has no handler for) and
declines everything else.
-}
fallback :: Recorder -> Text -> Value -> MCPServerT (Maybe (ProcessResult Value))
fallback r mthd req_params = do
    liftIO $ modifyIORef (rec_calls r) (++ [(mthd, req_params)])
    case mthd of
        "skills/list" -> pure $ Just $ ProcessSuccess skillsResult
        "skills/reject" -> pure $ Just $ ProcessRPCError iNVALID_PARAMS "no such skill"
        "skills/fail" -> throwError "fallback failed"
        "skills/whoami" -> do
            observe (rec_seen r)
            pure $ Just $ ProcessSuccess $ object []
        "resources/subscribe" -> pure $ Just $ ProcessSuccess $ object ["via" .= ("fallback" :: Text)]
        "skills/ask" ->
            pure $
                Just $
                    ProcessClientInput "elicitation/create" (object ["message" .= ("which?" :: Text)]) $
                        \answer -> do
                            observe (rec_seen r)
                            pure $ ProcessSuccess $ object ["answer" .= answer]
        _ -> pure Nothing

-- | A result with @_meta@, to show it is post-processed like built-in results.
skillsResult :: Value
skillsResult =
    object
        [ "skills" .= [object ["name" .= ("deploy" :: Text)]]
        , "_meta" .= object ["io.example/total" .= (1 :: Int)]
        ]

handlersWith :: Recorder -> ProcessHandlers
handlersWith r = processHandlers{fallbackHandler = Just (fallback r)}

request :: Int -> Text -> Value -> Value
request req_id mthd req_params =
    object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= req_id
        , "method" .= mthd
        , "params" .= req_params
        ]

-- | A request without a @params@ member.
requestNoParams :: Int -> Text -> Value
requestNoParams req_id mthd =
    object ["jsonrpc" .= ("2.0" :: Text), "id" .= req_id, "method" .= mthd]

-- ---------------------------------------------------------------------------
-- Specs
-- ---------------------------------------------------------------------------

fallbackHandlerSpec :: Spec
fallbackHandlerSpec = describe "Catch-all method handler" $ do
    forM_ [authTransport, simpleTransport] httpSpec
    stdioSpec
    directSpec

withFallbackTransport ::
    Transport ->
    ((Application, [HTTP.Header], MVar MCPServerState, Recorder) -> IO a) ->
    IO a
withFallbackTransport t k = do
    r <- newRecorder
    st <- httpState (handlersWith r)
    (app, auth) <- transport_app t st
    k (app, auth, st, r)

-- | The single JSON-RPC response carried by an SSE response.
sseResult :: [Value] -> IO (RequestId, Value)
sseResult = \case
    [v] | Aeson.Success (JSONRPCResponse _ rid res) <- Aeson.fromJSON v -> pure (rid, res)
    other -> fail ("expected one JSON-RPC response, got " <> show other)

httpSpec :: Transport -> Spec
httpSpec t = describe (transport_name t) $ around (withFallbackTransport t) $ do
    it "serves a method the library does not know, post-processed like built-in results" $
        \(app, auth, _, r) -> do
            let req_params = object ["cursor" .= Aeson.Null]
            resp <- postJSON app auth (request 1 "skills/list" req_params)
            statusOf resp `shouldBe` 200
            (rid, res) <- sseResult (sseMessages resp)
            rid `shouldBe` toRequestId (1 :: Int)
            res `shouldBe` recurReplaceMeta skillsResult
            readIORef (rec_calls r) `shouldReturn` [("skills/list", req_params)]

    it "answers -32601 when it declines" $ \(app, auth, _, r) -> do
        resp <- postJSON app auth (request 2 "tasks/get" (object ["taskId" .= ("t1" :: Text)]))
        err <- sseError resp
        errorCode err `shouldBe` mETHOD_NOT_FOUND
        errorId err `shouldBe` toRequestId (2 :: Int)
        map fst <$> readIORef (rec_calls r) `shouldReturn` ["tasks/get"]

    it "can answer with a JSON-RPC error" $ \(app, auth, _, _) -> do
        resp <- postJSON app auth (request 3 "skills/reject" (object []))
        errorCode <$> sseError resp `shouldReturn` iNVALID_PARAMS

    it "answers a failure (Left) with -32603" $ \(app, auth, _, _) -> do
        resp <- postJSON app auth (request 4 "skills/fail" (object []))
        errorCode <$> sseError resp `shouldReturn` iNTERNAL_ERROR

    it "reads the current user and the request context" $ \(app, auth, st, r) -> do
        _ <- postJSON app (auth <> [("MCP-Protocol-Version", "2025-06-18")]) (requestNoParams 5 "skills/whoami")
        readIORef (rec_calls r) `shouldReturn` [("skills/whoami", Aeson.Null)]
        obs <- readIORef (rec_seen r)
        fmap fst obs `shouldBe` [expectedUser]
        fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just (Just "2025-06-18")]
        fmap (fmap request_http_headers . snd) obs
            `shouldBe` [Just (Just (jsonHeaders <> auth <> [("MCP-Protocol-Version", "2025-06-18")]))]
        mcp_request_context <$> readMVar st `shouldReturn` Nothing

    it "does not shadow built-in methods that have handlers" $ \(app, auth, _, r) -> do
        tools_resp <- postJSON app auth (toJSON $ createListToolsRequest 6)
        (_, tools_res) <- sseResult (sseMessages tools_resp)
        case Aeson.fromJSON tools_res of
            Aeson.Success (ListToolsResult{tools = ts}) -> length ts `shouldBe` 3
            Aeson.Error e -> expectationFailure e
        ping_resp <- postJSON app auth (toJSON createPingRequest)
        (_, ping_res) <- sseResult (sseMessages ping_resp)
        ping_res `shouldBe` object []
        readIORef (rec_calls r) `shouldReturn` []

    it "is consulted for a built-in method whose handler is unset" $ \(app, auth, _, r) -> do
        let req_params = object ["uri" .= ("resource://example/document" :: Text)]
        resp <- postJSON app auth (request 7 "resources/subscribe" req_params)
        (_, res) <- sseResult (sseMessages resp)
        res `shouldBe` object ["via" .= ("fallback" :: Text)]
        readIORef (rec_calls r) `shouldReturn` [("resources/subscribe", req_params)]

    it "can ask the client for input; the continuation sees the request context" $
        \(app, auth, st, r) -> do
            result_var <- newEmptyMVar
            _ <- forkIO $ do
                resp <- postJSON app (auth <> [versionHdr]) (request 8 "skills/ask" (object []))
                putMVar result_var resp
            pending_id <- awaitPending st
            let answer = JSONRPCResponse rPC_VERSION (toRequestId pending_id) (toJSON ("deploy" :: Text))
            ack <- postJSON app auth (toJSON answer)
            statusOf ack `shouldBe` 202
            resp <- takeMVar result_var
            case sseMessages resp of
                [_, final]
                    | Aeson.Success (JSONRPCResponse _ rid res) <- Aeson.fromJSON final -> do
                        rid `shouldBe` toRequestId (8 :: Int)
                        res `shouldBe` object ["answer" .= ("deploy" :: Text)]
                other -> expectationFailure ("expected two SSE events, got " <> show other)
            obs <- readIORef (rec_seen r)
            fmap fst obs `shouldBe` [expectedUser]
            fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just (Just "2025-06-18")]
            s <- readMVar st
            mcp_request_context s `shouldBe` Nothing
            IM.null (mcp_pending_responses s) `shouldBe` True

    it "ends a ProcessClientInput it returned with the client's error" $ \(app, auth, st, r) -> do
        result_var <- newEmptyMVar
        _ <- forkIO $ do
            resp <- postJSON app auth (request 9 "skills/ask" (object []))
            putMVar result_var resp
        pending_id <- awaitPending st
        let client_err = JSONRPCErrorInfo (-1) "user declined" Nothing
        ack <- postJSON app auth (toJSON (JSONRPCError rPC_VERSION (toRequestId pending_id) client_err))
        statusOf ack `shouldBe` 202
        resp <- takeMVar result_var
        case sseMessages resp of
            [_, final] | Aeson.Success err <- Aeson.fromJSON final -> do
                errorId err `shouldBe` toRequestId (9 :: Int)
                err `shouldBe` JSONRPCError rPC_VERSION (toRequestId (9 :: Int)) (clientInputErrorInfo "elicitation/create" client_err)
            other -> expectationFailure ("expected two SSE events, got " <> show other)
        -- The continuation never ran, and nothing is left behind.
        readIORef (rec_seen r) `shouldReturn` []
        s <- readMVar st
        mcp_request_context s `shouldBe` Nothing
        mcp_current_user s `shouldBe` Nothing
        IM.null (mcp_pending_responses s) `shouldBe` True
  where
    versionHdr = ("MCP-Protocol-Version", "2025-06-18")
    expectedUser
        | transport_name t == transport_name authTransport =
            Just (TestUser "conformance-user" "Test User" "test@example.com")
        | otherwise = Nothing

stdioSpec :: Spec
stdioSpec = describe "stdio transport" $ do
    it "is gated by initialize like any other method" $ do
        r <- newRecorder
        withStdioServerState (stdioState (handlersWith r)) $ \(h_read, h_write) -> do
            sendMsg h_write (request 1 "skills/list" (object []))
            JSONRPCError _ _ err <- recvError h_read
            code err `shouldBe` sERVER_NOT_INITIALIZED
            readIORef (rec_calls r) `shouldReturn` []

    it "serves, declines and errors after initialize" $ do
        r <- newRecorder
        withStdioServerState (stdioState (handlersWith r)) $ \(h_read, h_write) -> do
            initializeServer h_read h_write
            sendMsg h_write (request 2 "skills/list" (object []))
            JSONRPCResponse _ rid res <- recvResponse h_read
            rid `shouldBe` toRequestId (2 :: Int)
            res `shouldBe` recurReplaceMeta skillsResult
            sendMsg h_write (request 3 "tasks/get" (object []))
            JSONRPCError _ _ declined <- recvError h_read
            code declined `shouldBe` mETHOD_NOT_FOUND
            sendMsg h_write (request 4 "skills/reject" (object []))
            JSONRPCError _ _ rejected <- recvError h_read
            code rejected `shouldBe` iNVALID_PARAMS
            sendMsg h_write (toJSON createPingRequest)
            JSONRPCResponse _ _ pong <- recvResponse h_read
            pong `shouldBe` object []
            map fst <$> readIORef (rec_calls r) `shouldReturn` ["skills/list", "tasks/get", "skills/reject"]

    it "reads the request context" $ do
        r <- newRecorder
        withStdioServerState (stdioState (handlersWith r)) $ \(h_read, h_write) -> do
            initializeServer h_read h_write
            sendMsg h_write (requestNoParams 2 "skills/whoami")
            _ <- recvResponse h_read
            obs <- readIORef (rec_seen r)
            fmap fst obs `shouldBe` [Nothing]
            fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just (Just pROTOCOL_VERSION)]
            fmap (fmap request_era . snd) obs `shouldBe` [Just LegacyEra]

    it "can ask the client for input, answered with a result or an error" $ do
        r <- newRecorder
        withStdioServerState (stdioState (handlersWith r)) $ \(h_read, h_write) -> do
            initializeServer h_read h_write
            -- Answered with a result: the continuation runs with the context.
            sendMsg h_write (request 2 "skills/ask" (object []))
            JSONRPCRequest _ ask_id _ _ <- recvRequest h_read
            sendMsg h_write (JSONRPCResponse rPC_VERSION ask_id (toJSON ("deploy" :: Text)))
            JSONRPCResponse _ _ res <- recvResponse h_read
            res `shouldBe` object ["answer" .= ("deploy" :: Text)]
            obs <- readIORef (rec_seen r)
            fmap (fmap request_protocol_version . snd) obs `shouldBe` [Just (Just pROTOCOL_VERSION)]
            -- Answered with an error: the request ends with it.
            sendMsg h_write (request 3 "skills/ask" (object []))
            JSONRPCRequest _ ask_id' _ _ <- recvRequest h_read
            let client_err = JSONRPCErrorInfo (-1) "user declined" Nothing
            sendMsg h_write (JSONRPCError rPC_VERSION ask_id' client_err)
            JSONRPCError _ rid err <- recvError h_read
            rid `shouldBe` toRequestId (3 :: Int)
            err `shouldBe` clientInputErrorInfo "elicitation/create" client_err
            length <$> readIORef (rec_seen r) `shouldReturn` 1
  where
    recvRequest h = do
        line <- BS.hGetLine h
        case Aeson.eitherDecodeStrict' line of
            Right req -> pure req
            Left err -> fail ("expected a server-to-client request: " <> err)

-- | 'processMethod' called directly.
directSpec :: Spec
directSpec = describe "processMethod" $ do
    describe "with a fallback that accepts every method" $ do
        let accept_all calls = \mthd _ -> do
                liftIO $ modifyIORef calls (++ [mthd])
                pure $ Just $ ProcessSuccess $ object ["from" .= ("fallback" :: Text)]
            initParams =
                object
                    [ "protocolVersion" .= ("2025-06-18" :: Text)
                    , "capabilities" .= object []
                    , "clientInfo" .= object ["name" .= ("c" :: Text), "version" .= ("1" :: Text)]
                    ]
            -- The test server sets every handler but subscribe and unsubscribe.
            handled =
                [ ("initialize", initParams)
                , ("ping", Aeson.Null)
                , ("logging/setLevel", object ["level" .= ("debug" :: Text)])
                , ("resources/list", Aeson.Null)
                , ("resources/read", object ["uri" .= ("resource://example/document" :: Text)])
                , ("resources/templates/list", Aeson.Null)
                , ("tools/list", Aeson.Null)
                , ("tools/call", object ["name" .= ("constant-msg-tool" :: Text)])
                , ("prompts/list", Aeson.Null)
                , ("prompts/get", object ["name" .= ("code-review" :: Text), "arguments" .= object ["code" .= ("x" :: Text)]])
                ,
                    ( "completion/complete"
                    , object
                        [ "ref" .= object ["type" .= ("ref/prompt" :: Text), "name" .= ("code-review" :: Text)]
                        , "argument" .= object ["name" .= ("code" :: Text), "value" .= ("d" :: Text)]
                        ]
                    )
                ]
        forM_ handled $ \(mthd, mthd_params) ->
            it ("does not shadow " <> show mthd) $ do
                calls <- newIORef []
                let handlers = processHandlers{fallbackHandler = Just (accept_all calls)}
                res <- evalStateT (processMethod True mthd mthd_params) (stdioState handlers)
                readIORef calls `shouldReturn` []
                case res of
                    ProcessSuccess v -> v `shouldNotBe` object ["from" .= ("fallback" :: Text)]
                    ProcessRPCError c m -> expectationFailure ("unexpected error " <> show c <> " " <> show m)
                    ProcessServerError e -> expectationFailure ("unexpected server error " <> show e)
                    ProcessClientInput{} -> expectationFailure "unexpected client input"

        forM_ ["resources/subscribe", "resources/unsubscribe", "skills/list"] $ \mthd ->
            it ("is consulted for " <> show mthd <> ", which has no handler") $ do
                calls <- newIORef []
                let handlers = processHandlers{fallbackHandler = Just (accept_all calls)}
                _ <- evalStateT (processMethod True mthd (object [])) (stdioState handlers)
                readIORef calls `shouldReturn` [mthd]

    it "answers -32601 for an unknown method without a fallback, as before" $ do
        res <- evalStateT (processMethod True "skills/list" Aeson.Null) (stdioState processHandlers)
        case res of
            ProcessRPCError c _ -> c `shouldBe` mETHOD_NOT_FOUND
            _ -> expectationFailure "expected -32601"

    it "answers a built-in method with invalid params as before when the fallback declines" $ do
        r <- newRecorder
        let handlers = (handlersWith r){fallbackHandler = Just (\_ _ -> pure Nothing)}
        res <- evalStateT (processMethod True "resources/unsubscribe" (object [])) (stdioState handlers)
        case res of
            ProcessRPCError c _ -> c `shouldBe` iNVALID_PARAMS
            _ -> expectationFailure "expected -32602"

    it "is not consulted before initialize" $ do
        r <- newRecorder
        res <- evalStateT (processMethod False "skills/list" Aeson.Null) (stdioState (handlersWith r))
        case res of
            ProcessRPCError c _ -> c `shouldBe` sERVER_NOT_INITIALIZED
            _ -> expectationFailure "expected -32002"
        readIORef (rec_calls r) `shouldReturn` []
