{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module:      Main
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Main test suite for the MCP library
-}
module Main where

import MCP.CommonSpec qualified as CommonSpec
import MCP.FallbackHandlerSpec qualified as FallbackHandlerSpec
import MCP.HTTPConformance qualified as HTTPConformance
import MCP.Integration qualified as Integration
import MCP.ModernEraSpec qualified as ModernEraSpec
import MCP.RequestContextSpec qualified as RequestContextSpec
import MCP.SimpleHTTPIntegration qualified as SimpleHTTPIntegration
import MCP.StdioIntegration qualified as StdioIntegration
import MCP.WireCompatSpec qualified as WireCompatSpec
import Test.Hspec (describe, hspec)

-- | Main function to run all tests
main :: IO ()
main = hspec $ do
    describe "MCP Library" $ do
        CommonSpec.commonSpec
        HTTPConformance.httpConformanceSpec
        Integration.integrationSpec
        SimpleHTTPIntegration.simpleHTTPIntegrationSpec
        StdioIntegration.stdioIntegrationSpec
        RequestContextSpec.requestContextSpec
        FallbackHandlerSpec.fallbackHandlerSpec
        WireCompatSpec.wireCompatSpec
        ModernEraSpec.modernEraSpec
