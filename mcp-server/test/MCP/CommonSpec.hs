{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module:      MCP.CommonSpec
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Tests for the transport-agnostic core in "MCP.Server.Common", exercised
through 'processMethod' directly (the way downstream applications test
their tools).
-}
module MCP.CommonSpec (commonSpec) where

import Control.Monad.State.Lazy (evalStateT)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import MCP.Server.Common
import MCP.TestServer (initializeTestState)
import Test.Hspec

commonSpec :: Spec
commonSpec = describe "MCP.Server.Common" $ do
    describe "withToolHandlers" $ do
        it "answers an unknown tool name with -32602 (invalid params)" $ do
            res <- callTool "no-such-tool" (object [])
            case res of
                ProcessRPCError c _ -> c `shouldBe` iNVALID_PARAMS
                _ -> expectationFailure "expected a JSON-RPC error"

        it "answers missing required arguments with -32602" $ do
            res <- callTool "echo" (object [])
            case res of
                ProcessRPCError c _ -> c `shouldBe` iNVALID_PARAMS
                _ -> expectationFailure "expected a JSON-RPC error"

        it "runs a known tool" $ do
            res <- callTool "echo" (object ["text" .= ("hi" :: Text)])
            case res of
                ProcessSuccess _ -> pure ()
                _ -> expectationFailure "expected a successful result"

    describe "processMethod" $ do
        it "rejects non-lifecycle methods when told the server is not initialized" $ do
            res <- evalStateT (processMethod False "tools/list" Aeson.Null) toolState
            case res of
                ProcessRPCError c _ -> c `shouldBe` sERVER_NOT_INITIALIZED
                _ -> expectationFailure "expected -32002"

        it "processes methods when told the server is initialized" $ do
            res <- evalStateT (processMethod True "tools/list" Aeson.Null) toolState
            case res of
                ProcessSuccess _ -> pure ()
                _ -> expectationFailure "expected a successful result"
  where
    callTool :: Text -> Aeson.Value -> IO (ProcessResult Aeson.Value)
    callTool t_name args =
        evalStateT
            (processMethod True "tools/call" (object ["name" .= t_name, "arguments" .= args]))
            toolState

-- | A server state whose handlers come from 'withToolHandlers'.
toolState :: MCPServerState
toolState =
    initMCPServerState
        initializeTestState
        Nothing
        Nothing
        (ServerCapabilities Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
        (Implementation "common-spec" "0.0.0" Nothing)
        Nothing
        (withToolHandlers [echoTool] defaultProcessHandlers)
  where
    echoTool =
        toolHandler
            "echo"
            (Just "Echoes its text argument")
            (InputSchema "object" Nothing (Just ["text"]))
            (\args -> pure $ ProcessSuccess $ toolTextResult [maybe "" (const "ok") args])
