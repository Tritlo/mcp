{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module:      MCP.WireCompatSpec
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Pins the exact bytes the test server sends for a few requests, so that a
change to the library's types or routing that alters what existing clients
receive fails here, on the authenticated HTTP transport, the simple HTTP
transport and stdio.  The expected bodies were taken from the library before
@extensions@, the request context and the catch-all handler were added.
-}
module MCP.WireCompatSpec (wireCompatSpec) where

import Data.Aeson (encode, toJSON)
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as BSL
import MCP.TestServer (TestUser (..), createTestAppWithJWT)
import MCP.Server.HTTP (simpleHttpApp)
import MCP.SimpleHTTPIntegration (createSimpleHTTPTestState)
import MCP.StdioIntegration (withStdioServer)
import MCP.TestUtils (createInitializeRequest, createInitializedNotification, createListToolsRequest)
import System.IO (hFlush)
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Application, defaultRequest, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (..), SResponse (..), runSession, setPath, srequest)
import Servant.Auth.Server qualified as AuthServer
import Test.Hspec

wireCompatSpec :: Spec
wireCompatSpec = describe "Wire compatibility" $ do
    it "answers initialize with the same bytes as before" $ do
        resp <- postToTestServer (encode (toJSON createInitializeRequest))
        HTTP.statusCode (simpleStatus resp) `shouldBe` 200
        simpleBody resp `shouldBe` expectedInitialize

    it "answers tools/list with the same bytes as before" $ do
        resp <- postToTestServer (encode (toJSON (createListToolsRequest 2)))
        simpleBody resp `shouldBe` expectedToolsList

    it "answers an unknown method with the same bytes as before" $ do
        resp <-
            postToTestServer
                "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"skills/list\",\"params\":{}}"
        simpleBody resp `shouldBe` expectedMethodNotFound

    describe "simple HTTP transport" $ do
        it "answers initialize, tools/list and an unknown method with the same bytes as before" $ do
            state_var <- createSimpleHTTPTestState
            let app = simpleHttpApp state_var
                hdrs =
                    [ ("Content-Type", "application/json")
                    , ("Accept", "application/json, text/event-stream")
                    ]
            bodies <- mapM (fmap simpleBody . send app hdrs) [initializeBytes, toolsListBytes, unknownMethodBytes]
            bodies `shouldBe` [expectedInitialize, expectedToolsList, expectedMethodNotFound]

    describe "stdio transport" $ do
        it "answers initialize, tools/list and an unknown method with the same bytes as before" $
            withStdioServer $ \(h_read, h_write) -> do
                let exchange bytes = do
                        BSL.hPut h_write (bytes <> "\n")
                        hFlush h_write
                        BS.hGetLine h_read
                init_line <- exchange initializeBytes
                BSL.hPut h_write (encode (toJSON createInitializedNotification) <> "\n")
                hFlush h_write
                tools_line <- exchange toolsListBytes
                unknown_line <- exchange unknownMethodBytes
                [init_line, tools_line, unknown_line]
                    `shouldBe` [expectedStdioInitialize, expectedStdioToolsList, expectedStdioMethodNotFound]

initializeBytes, toolsListBytes, unknownMethodBytes :: LBS.ByteString
initializeBytes = encode (toJSON createInitializeRequest)
toolsListBytes = encode (toJSON (createListToolsRequest 2))
unknownMethodBytes = "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"skills/list\",\"params\":{}}"

-- | POST a body to @/mcp@ of the test server (authenticated transport).
postToTestServer :: LBS.ByteString -> IO SResponse
postToTestServer body = do
    (jwt_cfg, app) <- createTestAppWithJWT
    token <- AuthServer.makeJWT (TestUser "wire-user" "Wire User" "wire@example.com") jwt_cfg Nothing
    case token of
        Left err -> fail ("failed to create a test JWT: " <> show err)
        Right tok -> send app (("Authorization", "Bearer " <> LBS.toStrict tok) : jsonHeaders) body
  where
    jsonHeaders =
        [ ("Content-Type", "application/json")
        , ("Accept", "application/json, text/event-stream")
        ]

send :: Application -> [HTTP.Header] -> LBS.ByteString -> IO SResponse
send app hdrs body =
    runSession (srequest (SRequest (setPath raw_req "/mcp") body)) app
  where
    raw_req = defaultRequest{requestMethod = HTTP.methodPost, requestHeaders = hdrs}

expectedInitialize :: LBS.ByteString
expectedInitialize =
    "event: message\n\
    \data:{\"id\":1,\"jsonrpc\":\"2.0\",\"result\":{\"capabilities\":{\"completions\":{},\
    \\"logging\":{},\"prompts\":{},\"resources\":{},\"tools\":{\"listChanged\":true}},\
    \\"protocolVersion\":\"2025-06-18\",\"serverInfo\":{\"name\":\"test-server\",\
    \\"version\":\"1.0.0\"}}}\n\n"

expectedToolsList :: LBS.ByteString
expectedToolsList =
    "event: message\ndata:{\"id\":2,\"jsonrpc\":\"2.0\"\
    \,\"result\":{\"tools\":[{\"description\":\"An example tool that adds two numbers\"\
    \,\"inputSchema\":{\"properties\":{\"arg1\":{\"type\":\"number\"}\
    \,\"arg2\":{\"type\":\"number\"}},\"required\":[\"arg1\",\"arg2\"]\
    \,\"type\":\"object\"},\"name\":\"addition-tool\"\
    \,\"outputSchema\":{\"properties\":{\"result\":{\"type\":\"number\"}}\
    \,\"required\":[\"result\"],\"type\":\"object\"},\"title\":\"Addition Tool\"}\
    \,{\"description\":\"Another example tool\"\
    \,\"inputSchema\":{\"type\":\"object\"},\"name\":\"constant-msg-tool\"\
    \,\"outputSchema\":{\"properties\":{\"message\":{\"type\":\"string\"}}\
    \,\"required\":[\"message\"],\"type\":\"object\"}\
    \,\"title\":\"Constant Message Tool\"}\
    \,{\"description\":\"Returns the authenticated request user\"\
    \,\"inputSchema\":{\"type\":\"object\"},\"name\":\"current-user-tool\"\
    \,\"outputSchema\":{\"properties\":{\"result\":{\"type\":\"string\"}}\
    \,\"required\":[\"result\"],\"type\":\"object\"}\
    \,\"title\":\"Current User Tool\"}]}}\n\n"

expectedMethodNotFound :: LBS.ByteString
expectedMethodNotFound =
    "event: message\ndata:{\"error\":{\"code\":-32601\
    \,\"message\":\"Method not found\"},\"id\":3,\"jsonrpc\":\"2.0\"}\n\n"

-- | The stdio transport sends the same JSON as the SSE @data:@ line, unframed.
ssePayload :: LBS.ByteString -> BS.ByteString
ssePayload sse =
    LBS.toStrict $
        LBS.dropEnd 2 $
            LBS.drop (LBS.length "event: message\ndata:") sse

expectedStdioInitialize :: BS.ByteString
expectedStdioInitialize =
    "{\"id\":1,\"jsonrpc\":\"2.0\",\"result\":{\"capabilities\":{\"completions\":{},\
    \\"logging\":{},\"prompts\":{},\"resources\":{},\"tools\":{\"listChanged\":true}},\
    \\"protocolVersion\":\"2025-06-18\",\"serverInfo\":{\"name\":\"test-server-stdio\",\
    \\"version\":\"1.0.0\"}}}"

expectedStdioToolsList :: BS.ByteString
expectedStdioToolsList = ssePayload expectedToolsList

expectedStdioMethodNotFound :: BS.ByteString
expectedStdioMethodNotFound = ssePayload expectedMethodNotFound
