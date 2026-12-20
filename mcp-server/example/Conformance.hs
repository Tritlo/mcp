{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Fixtures of the official MCP conformance suite
(@npx \@modelcontextprotocol\/conformance server@), served by the example
with @--conformance@: the tools, resources and prompts the suite's
scenarios call by name.  They are test data, not examples of good tools.
-}
module Conformance (
    conformanceTools,
    conformanceResources,
    conformanceResourceTemplates,
    conformancePrompts,
    readConformanceResource,
    getConformancePrompt,
) where

import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import MCP.Server

-- | Tools the suite's @tools-call-*@ and @server-stateless@ scenarios call.
conformanceTools :: [ToolHandler]
conformanceTools =
    [ fixture "test_simple_text" "Returns simple text" $
        ProcessSuccess (toolTextResult ["This is a simple text response for testing."])
    , fixture "test_image_content" "Returns an image" $
        ProcessSuccess (blocks [ImageBlock (ImageContent "image" pngBase64 "image/png" Nothing Nothing)])
    , fixture "test_audio_content" "Returns audio" $
        ProcessSuccess (blocks [AudioBlock (AudioContent "audio" wavBase64 "audio/wav" Nothing Nothing)])
    , fixture "test_embedded_resource" "Returns an embedded resource" $
        ProcessSuccess $
            blocks
                [ embedded "test://embedded-resource" "text/plain" "This is an embedded resource content."
                ]
    , fixture "test_multiple_content_types" "Returns text, an image and a resource" $
        ProcessSuccess $
            blocks
                [ TextBlock (TextContent "text" "Multiple content types test:" Nothing Nothing)
                , ImageBlock (ImageContent "image" pngBase64 "image/png" Nothing Nothing)
                , embedded "test://mixed-content-resource" "application/json" "{\"test\":\"data\",\"value\":123}"
                ]
    , fixture "test_error_handling" "Always fails" $
        ProcessSuccess (toolTextError "This tool intentionally returns an error for testing")
    , fixture "test_logging_tool" "Would log; this server sends no log notifications" $
        ProcessSuccess (toolTextResult ["Logging tool executed"])
    , -- Mirrors its region argument into the Mcp-Param-Region header
      -- (x-mcp-header): the library checks the header against the argument.
      toolHandler
        "test_custom_headers"
        (Just "Mirrors the region argument into a header")
        ( InputSchema
            "object"
            ( Just $
                Map.fromList
                    [ ("region", object ["type" .= ("string" :: Text), "x-mcp-header" .= ("Region" :: Text)])
                    , ("query", object ["type" .= ("string" :: Text)])
                    ]
            )
            (Just ["region"])
        )
        (\_ -> pure (ProcessSuccess (toolTextResult ["Headers matched."])))
    , -- Needs the client's sampling capability: -32021 when it is not declared.
      toolHandler "test_missing_capability" (Just "Requires the sampling capability") emptySchema $ \_ ->
        requireClientCapabilities (object ["sampling" .= object []]) $
            pure (ProcessSuccess (toolTextResult ["The client declared sampling."]))
    ]
  where
    fixture t_name desc res = toolHandler t_name (Just desc) emptySchema (\_ -> pure res)
    emptySchema = InputSchema "object" Nothing Nothing
    blocks cs = CallToolResult{content = cs, structuredContent = Nothing, isError = Nothing, _meta = Nothing}
    embedded u mime txt =
        EmbeddedResourceBlock $
            EmbeddedResource "resource" (TextResource (TextResourceContents u txt (Just mime) Nothing)) Nothing Nothing

-- | Resources the @resources-*@ scenarios list and read.
conformanceResources :: [Resource]
conformanceResources =
    [ Resource "test://static-text" "static-text" Nothing (Just "Static text") (Just "text/plain") Nothing Nothing Nothing
    , Resource "test://static-binary" "static-binary" Nothing (Just "Static PNG") (Just "image/png") Nothing Nothing Nothing
    ]

-- | The template of the @resources-templates-read@ scenario.
conformanceResourceTemplates :: [ResourceTemplate]
conformanceResourceTemplates =
    [ ResourceTemplate
        { name = "template-data"
        , title = Nothing
        , uriTemplate = "test://template/{id}/data"
        , description = Just "Data for an id"
        , mimeType = Just "application/json"
        , annotations = Nothing
        , _meta = Nothing
        }
    ]

-- | Read a fixture resource, or 'Nothing' when the URI is not one.
readConformanceResource :: Text -> Maybe ReadResourceResult
readConformanceResource u = case u of
    "test://static-text" -> textRes "text/plain" "This is the content of the static text resource."
    "test://static-binary" -> Just (readResult (BlobResource (BlobResourceContents u pngBase64 (Just "image/png") Nothing)))
    _ -> case T.stripPrefix "test://template/" u >>= T.stripSuffix "/data" of
        Just ident
            | not (T.null ident) && not ("/" `T.isInfixOf` ident) ->
                textRes
                    "application/json"
                    ("{\"id\":\"" <> ident <> "\",\"templateTest\":true,\"data\":\"Data for ID: " <> ident <> "\"}")
        _ -> Nothing
  where
    textRes mime t = Just (readResult (TextResource (TextResourceContents u t (Just mime) Nothing)))
    readResult c = ReadResourceResult{contents = [c], _meta = Nothing}

-- | Prompts the @prompts-*@ scenarios get.
conformancePrompts :: [Prompt]
conformancePrompts =
    [ prompt "test_simple_prompt" []
    , prompt "test_prompt_with_arguments" ["arg1", "arg2"]
    , prompt "test_prompt_with_embedded_resource" ["resourceUri"]
    , prompt "test_prompt_with_image" []
    ]
  where
    prompt n args =
        Prompt
            { name = n
            , title = Nothing
            , description = Just "Conformance fixture"
            , arguments =
                if null args
                    then Nothing
                    else Just [PromptArgument a Nothing Nothing (Just True) | a <- args]
            , _meta = Nothing
            }

-- | Get a fixture prompt, or 'Nothing' when the name is not one.
getConformancePrompt :: GetPromptParams -> Maybe GetPromptResult
getConformancePrompt (GetPromptParams p_name args) = case p_name of
    "test_simple_prompt" -> Just (promptResult [user (textBlock "This is a simple prompt for testing.")])
    "test_prompt_with_arguments" ->
        Just $
            promptResult
                [ user $
                    textBlock $
                        "Prompt with arguments: arg1='" <> arg "arg1" <> "', arg2='" <> arg "arg2" <> "'"
                ]
    "test_prompt_with_embedded_resource" ->
        Just $
            promptResult
                [ user $
                    EmbeddedResourceBlock $
                        EmbeddedResource
                            "resource"
                            ( TextResource
                                (TextResourceContents (arg "resourceUri") "Embedded resource content for testing." (Just "text/plain") Nothing)
                            )
                            Nothing
                            Nothing
                , user (textBlock "Please process the embedded resource above.")
                ]
    "test_prompt_with_image" ->
        Just $
            promptResult
                [ user (ImageBlock (ImageContent "image" pngBase64 "image/png" Nothing Nothing))
                , user (textBlock "Please analyze the image above.")
                ]
    _ -> Nothing
  where
    arg k = maybe "" (Map.findWithDefault "" k) args
    textBlock t = TextBlock (TextContent "text" t Nothing Nothing)
    user c = PromptMessage{role = User, content = c}
    promptResult msgs = GetPromptResult{description = Nothing, messages = msgs, _meta = Nothing}

-- | A 1x1 red PNG.
pngBase64 :: Text
pngBase64 = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR4nGP4z8AAAAMBAQDJ/pLvAAAAAElFTkSuQmCC"

-- | A WAV file with a single silent sample.
wavBase64 :: Text
wavBase64 = "UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAIA+AAACABAAZGF0YQIAAAAAAA=="
