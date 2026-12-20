{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module:      MCP.Server.HTTP.Internal
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Shared internals for HTTP-based MCP transports.

Both HTTP transports in "MCP.Server.HTTP", the authenticated
transport t'MCP.Server.HTTP.MCPAPI', whose scheme is chosen by 'MCPAuth',
and the unauthenticated 'MCP.Server.HTTP.simpleHttpApp', are
Servant t'Servant.API.Raw' endpoints that hand every request at @\/mcp@ to
'mcpHTTPApplication'.  That WAI application reads the request into
a t'MCPHTTPRequest' (method, headers, body) and runs the core,
'handleMCPHTTPRequest', which decides the complete t'MCPHTTPResponse':
status, headers and body.  The core is pure with respect to HTTP framing,
so it can be tested and reused without Servant.

The core implements the Streamable HTTP transport of two MCP revisions on
the same endpoint, and decides per request which one a request belongs to
(its t'ProtocolEra', see "MCP.Server.Modern"): a request whose
@params._meta@ names a protocol version, whose method is
@server\/discover@, or whose @MCP-Protocol-Version@ header names a
revision of 'sUPPORTED_MODERN_PROTOCOL_VERSIONS' is served statelessly by
revision @2026-07-28@ (the 'ModernEra'); every other request by the
session-based revision @2025-06-18@ (the 'LegacyEra').

For every message:

* An @Origin@ header the 'mcp_origin_policy' does not accept (by default
  every @Origin@ is refused): @403@, no body.
* Any method but @POST@: @405@ with @Allow: POST@ (no standalone SSE stream
  is offered on @GET@, and there are no sessions to @DELETE@).
* A @Content-Type@ other than @application\/json@: @415@.
* A body that is not JSON: @400@ with JSON-RPC error @-32700@; JSON that is
  not a single JSON-RPC message, any message with a @jsonrpc@ version other
  than @2.0@, or a request with an invalid @id@: @400@ with JSON-RPC error
  @-32600@.
* A notification: @202 Accepted@, no body (in both eras; revision
  @2026-07-28@ defines no client notifications on HTTP and no header rules
  for them).

Legacy era (@2025-06-18@):

* A request: @200@, @Content-Type: text\/event-stream@, an SSE stream
  carrying the response (preceded by any server-to-client request a handler
  makes through 'ProcessClientInput').  Requests are not gated on
  @initialize@ (there are no sessions to tie it to).  An @Accept@ header
  that excludes @text\/event-stream@: @406@.
* A response or error that answers a pending server-to-client request:
  @202 Accepted@, no body.  One that no request waits for: @400@ with
  JSON-RPC error @-32600@ and no id.
* An @MCP-Protocol-Version@ header other than @2025-06-18@ (the revision
  @initialize@ negotiates) or @2025-03-26@ (tolerated, because the
  @2025-06-18@ transport tells servers to assume it when the header is
  absent): @400@ with JSON-RPC error @-32600@ (data: @supported@ is
  'sUPPORTED_LEGACY_PROTOCOL_VERSIONS', @requested@).  Without the header
  the request is served as before.

Modern era (@2026-07-28@), checked in this order:

1. A request id of @null@: @400@, @-32600@, sent without an @id@ member.
2. @params._meta@ without @io.modelcontextprotocol\/protocolVersion@ (a
   string): @400@, @-32602@.
3. The request headers ('modernHeaderMismatch'): @MCP-Protocol-Version@ must
   equal the @_meta@ version, @Mcp-Method@ the JSON-RPC method, and, for
   @tools\/call@, @prompts\/get@ and @resources\/read@, @Mcp-Name@ the
   tool or prompt name or resource URI (decoded first when it is written as
   @=?base64?...?=@).  Missing, mismatched, malformed, or repeated with
   different values: @400@, @-32020@ (a body without the string name or
   URI: @400@, @-32602@).
4. A protocol version this server does not implement: @400@, @-32022@ with
   @data.supported@ and @data.requested@, whatever the rest of @_meta@
   holds, so that a client probing with a newer version always gets an
   answer it recognises.
5. The rest of @_meta@: @io.modelcontextprotocol\/clientCapabilities@
   missing or not an object, or a malformed
   @io.modelcontextprotocol\/logLevel@: @400@, @-32602@.
6. An @Accept@ header that excludes @application\/json@ (for
   @subscriptions\/listen@: @text\/event-stream@): @406@.
7. The request is processed ('runModernRequest') and answered with a single
   JSON-RPC response, @Content-Type: application\/json@: @200@ for a result
   and for most errors, @404@ for @-32601@ (method not found; this includes
   the methods the revision removed, such as @initialize@ and @ping@),
   @400@ for @-32020@, @-32021@ and @-32022@.  An accepted
   @subscriptions\/listen@ is answered with an SSE stream instead: the
   acknowledgement, then an SSE comment every 15 seconds to keep the
   connection open, until the client closes it or 'mcp_listen_max_lifetime_ms'
   has passed, when the server ends the subscription gracefully (the
   JSON-RPC response to the listen request).  Each open stream holds a
   connection and a thread; the library sends no change notifications on
   it yet.

Server-to-client requests do not exist in the modern era: a handler that
returns 'ProcessClientInput' for a modern request ends it with an error
('MCP.Server.Modern.clientInputUnsupported'); multi round-trip requests,
the revision's replacement, are not supported yet.  @Mcp-Param-*@ headers
are checked by 'withToolHandlers' for the tools that mark parameters with
@x-mcp-header@ ('paramHeaderMismatch'), and ignored otherwise.

While a request's handler runs (and the continuation of a
'ProcessClientInput'), 'getCurrentUser' returns the authenticated user and
'getRequestContext' the request's t'RequestContext' ('httpRequestContext');
both are cleared afterwards.
-}
module MCP.Server.HTTP.Internal (
    -- * Raw request and response
    MCPHTTPRequest (..),
    MCPHTTPResponse (..),
    MCPHTTPBody (..),
    MCPEventStream (..),

    -- * Core request handler
    handleMCPHTTPRequest,
    httpRequestContext,
    modernHeaderMismatch,
    decodeHeaderValue,

    -- * WAI glue
    mcpHTTPApplication,
    mcpHTTPResponseToWai,
    renderSSEEvent,

    -- * SSE framing (Servant content type, kept for compatibility)
    JSONRPCFrame,
    JSONRPCEvent,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import GHC.Clock (getMonotonicTimeNSec)
import Control.Concurrent.MVar
import Control.Exception (finally, mask, uninterruptibleMask_)
import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.State.Lazy
import Data.Aeson (encode, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.IntMap qualified as IM
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import MCP.Server.Common
import MCP.Server.Modern
import Network.HTTP.Media ((//))
import Network.HTTP.Media qualified as Media
import Network.HTTP.Types (
    Method,
    RequestHeaders,
    ResponseHeaders,
    Status,
    hAccept,
    hContentType,
    methodPost,
    status200,
    status202,
    status400,
    status403,
    status404,
    status405,
    status406,
    status415,
 )
import Network.Wai qualified as Wai
import Servant.API (Accept (..), FramingRender (..), MimeRender (..))

-- ---------------------------------------------------------------------------
-- SSE framing types
-- ---------------------------------------------------------------------------

-- | Frame for JSON-RPC messages — appends a newline after each chunk.
data JSONRPCFrame

instance FramingRender JSONRPCFrame where
    framingRender _ f = fmap (\x -> f x <> "\n")

-- | Content-type for Server-Sent Events.
data JSONRPCEvent

instance Accept JSONRPCEvent where
    contentType _ = "text" // "event-stream"

instance MimeRender JSONRPCEvent JSONRPCMessage where
    mimeRender _ val =
        ("event: message\n" <>) $
            ("data:" <> encode (toJSON val) <> "\n")

{- | Render one JSON-RPC message as a complete SSE event, terminator included:

@
event: message
data:{...}

@

These are the same bytes the earlier Servant @StreamPost@ endpoint produced
('JSONRPCEvent' content, 'JSONRPCFrame' framing).
-}
renderSSEEvent :: JSONRPCMessage -> BSL.ByteString
renderSSEEvent msg = mimeRender (Proxy :: Proxy JSONRPCEvent) msg <> "\n"

-- ---------------------------------------------------------------------------
-- Raw request and response
-- ---------------------------------------------------------------------------

-- | An HTTP request to the MCP endpoint, as the core sees it.
data MCPHTTPRequest = MCPHTTPRequest
    { mcp_http_method :: Method
    -- ^ Request method, e.g. @POST@
    , mcp_http_headers :: RequestHeaders
    -- ^ All request headers
    , mcp_http_body :: IO BSL.ByteString
    -- ^ Reads the complete request body.  The core runs it at most once, and
    -- only after the @Origin@, method and @Content-Type@ checks have passed,
    -- so the body of a rejected request is never read into memory.
    }

-- | The complete HTTP response the core chose for a request.
data MCPHTTPResponse = MCPHTTPResponse
    { mcp_http_status :: Status
    , mcp_http_response_headers :: ResponseHeaders
    -- ^ Response headers, @Content-Type@ included where there is a body
    , mcp_http_response_body :: MCPHTTPBody
    }

-- | Body of an t'MCPHTTPResponse'.
data MCPHTTPBody
    = -- | No body (e.g. @202@, @405@)
      MCPHTTPBodyEmpty
    | -- | A fixed body (e.g. a JSON-RPC error on @400@, or a JSON-RPC
      -- response to a modern request)
      MCPHTTPBodyBytes BSL.ByteString
    | -- | An SSE stream of JSON-RPC messages, each rendered by 'renderSSEEvent'
      MCPHTTPBodySSE MCPEventStream

{- | A stream of JSON-RPC messages sent as SSE events.

Unlike Servant's @StepT@ it has no error step: every failure the core knows
about is turned into a JSON-RPC error message on the stream, so a stream is
never cut off after its @200@ status has been sent.
-}
data MCPEventStream
    = -- | End of the stream
      EventStop
    | -- | Send a message, then continue
      EventYield JSONRPCMessage MCPEventStream
    | {- | Send an SSE comment (@: keep-alive@), which carries no event, then
      continue.  Keeps a long-lived stream open through intermediaries and
      lets the server notice a client that went away (the write fails).
      -}
      EventKeepAlive MCPEventStream
    | -- | Run an action (e.g. wait for the client's answer), then continue
      EventAwait (IO MCPEventStream)
    | {- | Run an action that acquires something (e.g. registers a pending
      server-to-client request) and returns the rest of the stream together
      with a release action.  The action runs with asynchronous exceptions
      masked, and the release action runs when the rest of the stream ends,
      normally or because the thread serving the stream received an
      exception (for example a failed write, or the thread being killed).

      Known limitation: under Warp, a client that silently disconnects while
      the stream waits (neither reading nor writing) is not detected, so no
      exception arrives and the release action does not run until the wait
      ends.  Detecting that would need a wait timeout or keep-alive writes;
      only the @subscriptions\/listen@ stream writes keep-alives
      ('EventKeepAlive'), a wait for a client's answer has neither.
      -}
      EventScoped (IO (MCPEventStream, IO ()))

-- ---------------------------------------------------------------------------
-- WAI glue
-- ---------------------------------------------------------------------------

{- | WAI application for the MCP endpoint.

Expects the request's 'Wai.pathInfo' to be what is left after the endpoint
path (Servant's t'Servant.API.Raw' strips @mcp@): an empty path (or a single
trailing slash) is the endpoint itself, anything else is answered with
@404@.  The core reads the request body only when the request has passed
the checks that do not need it (see 'handleMCPHTTPRequest').

When @mb_user@ is @'Just' user@, the server calls @mcp_handler_init user@
on an @initialize@ request while 'mcp_server_initialized' is still unset
(authenticated transport), and 'getCurrentUser' returns the user while the
request's handler runs.  With 'Nothing' (@simpleHttpApp@) the init hook is
skipped.
-}
mcpHTTPApplication ::
    MVar MCPServerState ->
    -- | Authenticated user, if available
    Maybe MCPHandlerUser ->
    Wai.Application
mcpHTTPApplication state_var mb_user wai_req respond
    | not (endpointPath (Wai.pathInfo wai_req)) =
        respond $ Wai.responseLBS status404 [] ""
    | otherwise = do
        resp <-
            handleMCPHTTPRequest state_var mb_user $
                MCPHTTPRequest
                    { mcp_http_method = Wai.requestMethod wai_req
                    , mcp_http_headers = Wai.requestHeaders wai_req
                    , mcp_http_body = Wai.strictRequestBody wai_req
                    }
        respond (mcpHTTPResponseToWai resp)
  where
    endpointPath [] = True
    endpointPath [""] = True
    endpointPath _ = False

-- | Convert an t'MCPHTTPResponse' into a WAI response.
mcpHTTPResponseToWai :: MCPHTTPResponse -> Wai.Response
mcpHTTPResponseToWai MCPHTTPResponse{..} =
    case mcp_http_response_body of
        MCPHTTPBodyEmpty -> Wai.responseLBS mcp_http_status mcp_http_response_headers ""
        MCPHTTPBodyBytes bytes -> Wai.responseLBS mcp_http_status mcp_http_response_headers bytes
        MCPHTTPBodySSE stream ->
            Wai.responseStream mcp_http_status mcp_http_response_headers $ \write flush ->
                let loop EventStop = flush
                    loop (EventAwait next) = next >>= loop
                    loop (EventScoped acquire) = mask $ \restore -> do
                        (rest, release) <- acquire
                        restore (loop rest) `finally` release
                    loop (EventYield msg rest) = do
                        write (BB.lazyByteString (renderSSEEvent msg))
                        flush
                        loop rest
                    loop (EventKeepAlive rest) = do
                        write (BB.byteString ": keep-alive\n\n")
                        flush
                        loop rest
                 in loop stream

-- ---------------------------------------------------------------------------
-- Core request handler
-- ---------------------------------------------------------------------------

{- | Transport-agnostic HTTP request handler: decides status, headers and
body for one request to the MCP endpoint.

Checks, in this order: @Origin@ ('mcp_origin_policy', @403@), method
(@405@), @Content-Type@ (@415@), body (@400@); then the checks of the
request's era (see the module documentation).  The body is read only after
the first three checks have passed.  A notification is answered with @202@.
A response or error that matches a pending server-to-client request (see
'ProcessClientInput') is answered with @202@ and wakes the stream waiting
for it; with an error, that stream ends with 'clientInputErrorInfo' for the
original request.  A legacy request is processed with 'processMethod' and
answered with an SSE stream; a modern one with 'runModernRequest' and a
JSON response.  Authentication is not part of the core; the authenticated
transport checks it before calling here, so it comes before every era
decision.

The HTTP transports have no sessions, so requests are not gated on
'mcp_server_initialized': a request is processed whether or not any client
has sent @initialize@ (see 'processMethod').  The flag is still set by a
legacy @initialize@ and still decides when @mcp_handler_init@ runs; modern
requests neither read nor change it, nor run @mcp_handler_init@.
@mcp_handler_finalize@ runs after every request of either era that reached
the handlers; a request rejected during validation (a @4xx@ answer before
any handler ran) does not run it.  The debug output on stdout (requests
and responses, when 'mcp_log_level' is @Debug@) follows the process-wide
log level for both eras.
-}
handleMCPHTTPRequest ::
    MVar MCPServerState ->
    -- | Authenticated user, if available (see 'mcpHTTPApplication')
    Maybe MCPHandlerUser ->
    MCPHTTPRequest ->
    IO MCPHTTPResponse
handleMCPHTTPRequest state_var mb_user req@MCPHTTPRequest{..} = do
    policy <- mcp_origin_policy <$> readMVar state_var
    if originAllowed policy mcp_http_headers
        then handleAllowedRequest state_var mb_user req
        else return (emptyResponse status403 [])

-- | 'handleMCPHTTPRequest' once the @Origin@ check has passed.
handleAllowedRequest ::
    MVar MCPServerState ->
    Maybe MCPHandlerUser ->
    MCPHTTPRequest ->
    IO MCPHTTPResponse
handleAllowedRequest state_var mb_user MCPHTTPRequest{..}
    | mcp_http_method /= methodPost = return methodNotAllowed
    | not jsonContentType = return (emptyResponse status415 [])
    | otherwise = do
        body <- mcp_http_body
        case Aeson.eitherDecode body of
            Left err ->
                return $ withoutReadableId pARSE_ERROR ("Parse error: " <> T.pack err)
            Right json_value -> case Aeson.fromJSON json_value of
                Aeson.Error err ->
                    return $
                        withoutReadableId
                            iNVALID_REQUEST
                            ("Invalid JSON-RPC message: " <> T.pack err)
                Aeson.Success msg -> do
                    logDebug "[request] " (encode msg)
                    handleMessage msg
  where
    jsonContentType =
        case lookup hContentType mcp_http_headers of
            Nothing -> False
            Just ct -> isJust (Media.matchContent ["application" // "json"] ct)
    accepts media_type =
        isJust $
            Media.matchAccept [media_type] $
                fromMaybe "*/*" (lookup hAccept mcp_http_headers)

    logDebug :: BSL.ByteString -> BSL.ByteString -> IO ()
    logDebug prefix body = do
        lvl <- mcp_log_level <$> readMVar state_var
        case lvl of
            Just level | level >= Debug -> BSL.putStrLn (prefix <> body)
            _ -> return ()

    -- The MCP-Protocol-Version header (without surrounding whitespace);
    -- 'Left' when it is malformed or sent more than once with different
    -- values.
    versionHeader :: Either Text (Maybe Text)
    versionHeader = requestHeaderValue False "MCP-Protocol-Version" mcp_http_headers

    modernVersionHeader :: Bool
    modernVersionHeader = either (const False) (maybe False isModernProtocolVersion) versionHeader

    -- A message is modern when its body says so (requestEra), or when the
    -- MCP-Protocol-Version header names a modern revision: such a request
    -- without _meta is a malformed modern request, not a legacy one.
    httpEra :: Text -> Aeson.Value -> ProtocolEra
    httpEra mthd params
        | requestEra mthd params == ModernEra = ModernEra
        | modernVersionHeader = ModernEra
        | otherwise = LegacyEra

    -- 2025-06-18: a request with an unsupported MCP-Protocol-Version header
    -- is answered with 400; without the header it is served as before.
    legacyVersionError :: Maybe RequestId -> Maybe MCPHTTPResponse
    legacyVersionError mb_id = case versionHeader of
        Right Nothing -> Nothing
        Right (Just v)
            | v `elem` legacyHeaderVersions -> Nothing
            | otherwise ->
                Just $
                    legacyBadRequest
                        "Bad Request: unsupported MCP-Protocol-Version header"
                        ( Just $
                            object
                                [ "supported" .= sUPPORTED_LEGACY_PROTOCOL_VERSIONS
                                , "requested" .= v
                                ]
                        )
        Left why -> Just $ legacyBadRequest ("Bad Request: " <> why) Nothing
      where
        legacyBadRequest msg err_data =
            jsonError status400 (fromMaybe (RequestId Aeson.Null) mb_id) $
                JSONRPCErrorInfo iNVALID_REQUEST msg err_data

    -- A 400 whose id cannot be read (a malformed body, a batch, a message
    -- without method, an unusable id).  When the MCP-Protocol-Version header
    -- names a modern revision the error has no id member, as the 2026-07-28
    -- schema has it; otherwise "id": null, as before (legacy bytes kept).
    withoutReadableId :: Int -> Text -> MCPHTTPResponse
    withoutReadableId code msg
        | modernVersionHeader = jsonErrorWithoutId status400 (JSONRPCErrorInfo code msg Nothing)
        | otherwise = badRequest code msg Nothing

    -- A response or error answers a legacy server-to-client request; the
    -- modern revision has none.
    answerVersionError :: Maybe MCPHTTPResponse
    answerVersionError
        | modernVersionHeader =
            Just $
                withoutReadableId iNVALID_REQUEST $
                    "Bad Request: protocol version 2026-07-28 has no server-to-client requests, "
                        <> "so the server expects no responses"
        | otherwise = legacyVersionError Nothing

    handleMessage :: JSONRPCMessage -> IO MCPHTTPResponse
    handleMessage = \case
        -- Notifications are accepted and not processed further.
        NotificationMessage (JSONRPCNotification jsonrpc mthd params)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | httpEra mthd params == ModernEra -> return accepted
            | Just err <- legacyVersionError Nothing -> return err
            | otherwise -> return accepted
        -- A client's answer to a server-to-client request, a result or an
        -- error, wakes the request waiting for it.
        ResponseMessage (JSONRPCResponse jsonrpc answer_id result)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | Just err <- answerVersionError -> return err
            | otherwise -> deliverAnswer answer_id (Right result)
        ErrorMessage (JSONRPCError jsonrpc answer_id err_info)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | Just err <- answerVersionError -> return err
            | otherwise -> deliverAnswer answer_id (Left err_info)
        RequestMessage (JSONRPCRequest jsonrpc req_id method params)
            | jsonrpc /= rPC_VERSION ->
                return $ case validId req_id of
                    Just i -> badRequest iNVALID_REQUEST invalidVersionMessage (Just i)
                    Nothing -> withoutReadableId iNVALID_REQUEST invalidVersionMessage
            | not (isValidRequestId req_id) ->
                return $
                    withoutReadableId
                        iNVALID_REQUEST
                        "Invalid request ID, must be string, number, or null"
            | httpEra method params == ModernEra -> handleModernRequest req_id method params
            | Just err <- legacyVersionError (Just req_id) -> return err
            | not (accepts ("text" // "event-stream")) -> return (emptyResponse status406 [])
            | otherwise -> do
                stream <- processRequest req_id method params
                return $
                    MCPHTTPResponse
                        { mcp_http_status = status200
                        , mcp_http_response_headers = [(hContentType, "text/event-stream")]
                        , mcp_http_response_body = MCPHTTPBodySSE stream
                        }

    validId req_id
        | isValidRequestId req_id = Just req_id
        | otherwise = Nothing

    invalidVersion = withoutReadableId iNVALID_REQUEST invalidVersionMessage

    invalidVersionMessage = "Invalid jsonrpc version, must be '" <> rPC_VERSION <> "'"

    -- Hand a client's answer to the pending server-to-client request with the
    -- same id, removing the entry in the same step.  An answer that no request
    -- waits for is rejected and touches no entry.  The random id is the only
    -- binding between the answer and the waiting request; who sends the
    -- answer is not checked (see 'ProcessClientInput').
    deliverAnswer :: RequestId -> Either JSONRPCErrorInfo Aeson.Value -> IO MCPHTTPResponse
    deliverAnswer (RequestId answer_id) answer =
        case Aeson.fromJSON answer_id of
            Aeson.Error _ -> return unexpectedAnswer
            Aeson.Success req_index -> do
                mb_mvar <- modifyMVar state_var $ \cur_st ->
                    let pending = mcp_pending_responses cur_st
                     in return
                            ( cur_st{mcp_pending_responses = IM.delete req_index pending}
                            , IM.lookup req_index pending
                            )
                case mb_mvar of
                    Nothing -> return unexpectedAnswer
                    Just mvar -> do
                        _ <- tryPutMVar mvar answer
                        return accepted

    unexpectedAnswer =
        badRequest iNVALID_REQUEST "Server received unexpected response" Nothing

    -- -----------------------------------------------------------------------
    -- Modern era (2026-07-28)
    -- -----------------------------------------------------------------------

    handleModernRequest :: RequestId -> Text -> Aeson.Value -> IO MCPHTTPResponse
    handleModernRequest req_id@(RequestId raw_id) method params
        | raw_id == Aeson.Null =
            -- The id could not be used: a modern error then has no id.
            return $
                jsonErrorWithoutId status400 $
                    JSONRPCErrorInfo
                        iNVALID_REQUEST
                        "Invalid request ID, must be a string or a number"
                        Nothing
        | otherwise = case requestMetaVersion params of
            Left err -> return $ invalidMeta err
            Right version
                | Just err <- modernHeaderMismatch mcp_http_headers version method params ->
                    return $ jsonError status400 req_id err
                | Just err <- unsupportedVersionError version ->
                    return $ jsonError status400 req_id err
                | otherwise -> case parseRequestMeta params of
                    Left err -> return $ invalidMeta err
                    Right meta
                        | not (accepts required_media) -> return (emptyResponse status406 [])
                        | otherwise -> runModern meta
      where
        invalidMeta err =
            jsonError status400 req_id $
                JSONRPCErrorInfo iNVALID_PARAMS ("Invalid params: " <> err) Nothing
        runModern meta = do
                    outcome <-
                        runHandler (modernRequestContext meta (Just mcp_http_headers)) $
                            runModernRequest method params
                    logDebug ("[response] " <> BSL.fromStrict (encodeUtf8 method) <> " -> ") $
                        case outcome of
                            ModernReply (Right v) -> encode v
                            ModernReply (Left e) -> encode e
                            ModernListen _ -> "subscription"
                    finalize
                    st_now <- readMVar state_var
                    return $ case outcome of
                        ModernReply (Right v) ->
                            jsonResponse status200 $
                                ResponseMessage (JSONRPCResponse rPC_VERSION req_id v)
                        ModernReply (Left err) -> jsonError (modernErrorStatus err) req_id err
                        ModernListen lifetime ->
                            MCPHTTPResponse
                                { mcp_http_status = status200
                                , mcp_http_response_headers =
                                    [ (hContentType, "text/event-stream")
                                    , ("X-Accel-Buffering", "no")
                                    ]
                                , mcp_http_response_body =
                                    MCPHTTPBodySSE $
                                        EventYield (subscriptionAcknowledgement req_id) $
                                            listenRest lifetime (subscriptionClosure st_now req_id)
                                }
        required_media
            | method == "subscriptions/listen" = "text" // "event-stream"
            | otherwise = "application" // "json"

    -- -----------------------------------------------------------------------
    -- Legacy era (2025-06-18)
    -- -----------------------------------------------------------------------

    processRequest :: RequestId -> Text -> Aeson.Value -> IO MCPEventStream
    processRequest req_id method params = do
        server_initialized <- mcp_server_initialized <$> readMVar state_var

        -- Initialize handler state on first initialize request
        -- (only when an authenticated user is available)
        case mb_user of
            Just auth_user ->
                when (not server_initialized && method == "initialize") $
                    modifyMVar_ state_var $
                        \cur_st@MCPServerState
                            { mcp_handler_state = handler_st
                            , mcp_handler_init = mb_handler_init
                            } -> case mb_handler_init of
                                Nothing -> return cur_st
                                Just handler_init -> do
                                    h_st' <- handler_init auth_user handler_st
                                    return cur_st{mcp_handler_state = h_st'}
            Nothing -> return ()

        -- Process the request routing to the appropriate handler.
        -- Set mcp_current_user and mcp_request_context while the handler
        -- runs, then clear them before releasing the shared state. Handlers
        -- read them via getCurrentUser and getRequestContext. If the handler
        -- throws, modifyMVar puts the state from before the request back.
        --
        -- HTTP has no sessions: mcp_server_initialized is shared by every
        -- client of the process, so it says nothing about the client sending
        -- this request. Requests are processed as if initialized (see
        -- processMethod).
        (res, err_data) <-
            runHandler legacy_context $
                processMethod True method params >>= \r -> (,) r <$> takeErrorData r

        -- Log the response if debug level
        logDebug ("[response] " <> BSL.fromStrict (encodeUtf8 method) <> " -> ") $
            case res of
                ProcessSuccess val -> encode val
                ProcessRPCError code msg -> encode $ object ["error" .= msg, "code" .= code]
                ProcessServerError err -> encode $ object ["serverError" .= err]
                ProcessClientInput{} -> "client-input"

        -- Get the stream to return
        stream <- resultStream req_id res err_data

        finalize
        return stream

    resultStream ::
        RequestId -> ProcessResult Aeson.Value -> Maybe Aeson.Value -> IO MCPEventStream
    resultStream req_id res err_data = case res of
        ProcessServerError err ->
            return $ EventYield (errorMessage req_id iNTERNAL_ERROR err Nothing) EventStop
        ProcessRPCError code msg ->
            return $ EventYield (errorMessage req_id code msg err_data) EventStop
        ProcessSuccess response ->
            return $
                flip EventYield EventStop $
                    ResponseMessage $
                        JSONRPCResponse rPC_VERSION req_id (legacyResultValue $ toJSON response)
        -- The pending entry is registered when the stream reaches this point
        -- and removed when the client's answer arrives, when the rest of the
        -- stream ends, or when the serving thread receives an exception. A
        -- client that disconnects silently while we wait is not noticed (see
        -- EventScoped), so its entry and thread stay until the wait ends.
        ProcessClientInput ci_mthd ci_params ci_cont ->
            return $ EventScoped $ do
                mvar <- newEmptyMVar
                -- A random id (see 'newServerRequestId'), drawn under the
                -- state lock so it is unique among the pending entries.
                r_id <- modifyMVar state_var $ \cur_st -> do
                    let pending = mcp_pending_responses cur_st
                    pr_id <- newServerRequestId pending
                    return
                        ( cur_st{mcp_pending_responses = IM.insert pr_id mvar pending}
                        , pr_id
                        )
                -- The release takes the state lock, which another request may
                -- hold for a long tool call. modifyMVar_ is interruptible, so
                -- a second asynchronous exception while waiting for the lock
                -- would skip the release and leak the entry; run it
                -- uninterruptibly so it always completes.
                let release =
                        uninterruptibleMask_ $ modifyMVar_ state_var $ \cur_st ->
                            return
                                cur_st{mcp_pending_responses = IM.delete r_id (mcp_pending_responses cur_st)}
                    server_req_id = RequestId $ Aeson.Number $ fromIntegral r_id
                    msg = RequestMessage $ JSONRPCRequest rPC_VERSION server_req_id ci_mthd ci_params
                    rest =
                        EventYield msg $
                            EventAwait $
                                takeMVar mvar >>= \case
                                    Left err_info ->
                                        return $
                                            flip EventYield EventStop $
                                                ErrorMessage $
                                                    JSONRPCError rPC_VERSION req_id $
                                                        clientInputErrorInfo ci_mthd err_info
                                    Right ci_resp -> do
                                        (result, cont_data) <-
                                            runHandler legacy_context $
                                                runExceptT (ci_cont ci_resp) >>= \r ->
                                                    (,) r <$> takeErrorData (continuationResult r)
                                        case result of
                                            Left err ->
                                                resultStream req_id (ProcessServerError err) Nothing
                                            Right response -> resultStream req_id response cont_data
                return (rest, release)

    legacy_context :: RequestContext
    legacy_context = httpRequestContext mcp_http_headers

    -- The result of a ProcessClientInput continuation, a 'Left' from it
    -- taken as a server error.
    continuationResult = either ProcessServerError (\cont_res -> cont_res)

    -- -----------------------------------------------------------------------
    -- Shared
    -- -----------------------------------------------------------------------

    -- Run an action on the shared state with the current user and the
    -- request context set, clearing both before the state is released. If
    -- the action throws, modifyMVar puts the state from before back.
    runHandler :: RequestContext -> StateT MCPServerState IO a -> IO a
    runHandler ctx action =
        modifyMVar state_var $ \cur_st -> do
            let cur_st_with_user = cur_st{mcp_current_user = mb_user}
            (result, final_st) <-
                runStateT (withClearedErrorData (withRequestContext ctx action)) cur_st_with_user
            pure (final_st{mcp_current_user = Nothing}, result)

    -- Finalize handler state after a request
    finalize :: IO ()
    finalize =
        modifyMVar_ state_var $
            \st@MCPServerState
                { mcp_handler_state = handler_st
                , mcp_handler_finalize = mb_finalizer
                } -> do
                    case mb_finalizer of
                        Nothing -> return st
                        Just handler_finalize -> do
                            handler_st' <- handler_finalize handler_st
                            return st{mcp_handler_state = handler_st'}

{- | The @MCP-Protocol-Version@ values a legacy request may carry: the
revision @initialize@ negotiates ('sUPPORTED_LEGACY_PROTOCOL_VERSIONS'), and
@2025-03-26@, which the @2025-06-18@ transport itself tells servers to assume
when the header is absent, so naming it explicitly is tolerated too.
-}
legacyHeaderVersions :: [Text]
legacyHeaderVersions = sUPPORTED_LEGACY_PROTOCOL_VERSIONS <> ["2025-03-26"]

{- | The rest of an accepted @subscriptions\/listen@ stream after its
acknowledgement: a keep-alive comment every 15 seconds until the client
closes the connection or, when a maximum lifetime (milliseconds) is given,
until it has passed; then the closing message (the response to the listen
request) and the end of the stream.

The deadline is computed in 'Integer' nanoseconds, so a lifetime of any
size (up to @Just maxBound@) cannot overflow and wrap around to a deadline
in the past; a lifetime too long to pass on the monotonic clock simply never
ends the stream.
-}
listenRest :: Maybe Int -> JSONRPCMessage -> MCPEventStream
listenRest Nothing _ = forever_
  where
    forever_ = EventAwait (threadDelay keepAliveMicros >> return (EventKeepAlive forever_))
listenRest (Just lifetime_ms) closing = EventAwait $ do
    start <- nowNSec
    let deadline = start + toInteger (max 0 lifetime_ms) * 1000000
        go = EventAwait $ do
            now <- nowNSec
            if now >= deadline
                then return (EventYield closing EventStop)
                else do
                    let left_us = (deadline - now) `div` 1000
                    threadDelay (fromInteger (min (toInteger keepAliveMicros) left_us))
                    later <- nowNSec
                    return $
                        if later >= deadline
                            then EventYield closing EventStop
                            else EventKeepAlive go
    return go
  where
    nowNSec = toInteger <$> getMonotonicTimeNSec

keepAliveMicros :: Int
keepAliveMicros = 15000000

-- | The HTTP status of a modern request's JSON-RPC error.
modernErrorStatus :: JSONRPCErrorInfo -> Status
modernErrorStatus (JSONRPCErrorInfo code _ _)
    | code == mETHOD_NOT_FOUND = status404
    | code
        `elem` [hEADER_MISMATCH, mISSING_REQUIRED_CLIENT_CAPABILITY, uNSUPPORTED_PROTOCOL_VERSION] =
        status400
    | otherwise = status200

{- | Check the request headers of a modern request against its body, as the
Streamable HTTP transport of revision @2026-07-28@ requires, given the
protocol version the body's @_meta@ names.  'Nothing' when they match;
otherwise the JSON-RPC error to answer with (status @400@):

* @MCP-Protocol-Version@ must be present and equal the @_meta@ protocol
  version;
* @Mcp-Method@ must be present and equal the JSON-RPC method;
* for @tools\/call@ and @prompts\/get@, @Mcp-Name@ must be present and
  equal @params.name@; for @resources\/read@, @params.uri@.

These are answered with @-32020@ ('hEADER_MISMATCH').  A request whose
body has no string @params.name@ (or @params.uri@) where one is required is
malformed: @-32602@ ('iNVALID_PARAMS').

Header names are compared case-insensitively, values case-sensitively,
after removing surrounding spaces and tabs (see 'requestHeaderValue').
Values quoted in the error message are shortened ('quoteClientValue').  An
@Mcp-Name@ value written as @=?base64?...?=@ is decoded first.  A value
with characters a header value must not carry, invalid Base64 in the
encoded form, or a header sent more than once with different values is a
mismatch too.

The checks run in the order listed.  @Mcp-Param-*@ headers belong to tool
parameters marked with @x-mcp-header@; 'withToolHandlers' checks them
against the called tool's schema (see 'paramHeaderMismatch').
-}
modernHeaderMismatch :: RequestHeaders -> Text -> Text -> Aeson.Value -> Maybe JSONRPCErrorInfo
modernHeaderMismatch hdrs version mthd params =
    check "MCP-Protocol-Version" False version
        <|> check "Mcp-Method" False mthd
        <|> case nameMember of
            Nothing -> Nothing
            Just member -> case bodyString member of
                Nothing ->
                    Just $
                        JSONRPCErrorInfo
                            iNVALID_PARAMS
                            ("Invalid params: params." <> member <> " must be a string")
                            Nothing
                Just body_value -> check "Mcp-Name" True body_value
  where
    nameMember = case mthd of
        "tools/call" -> Just "name"
        "prompts/get" -> Just "name"
        "resources/read" -> Just "uri"
        _ -> Nothing
    bodyString member = case params of
        Aeson.Object o | Just (Aeson.String v) <- KM.lookup (Key.fromText member) o -> Just v
        _ -> Nothing

    mismatch msg = Just (JSONRPCErrorInfo hEADER_MISMATCH ("Header mismatch: " <> msg) Nothing)

    check :: Text -> Bool -> Text -> Maybe JSONRPCErrorInfo
    check name encoded body_value =
        case requestHeaderValue encoded (fromString (T.unpack name)) hdrs of
            Left why -> mismatch why
            Right Nothing -> mismatch ("required header " <> name <> " is missing")
            Right (Just hv)
                | hv == body_value -> Nothing
                | otherwise ->
                    mismatch $
                        name
                            <> " header value '"
                            <> quoteClientValue hv
                            <> "' does not match body value '"
                            <> quoteClientValue body_value
                            <> "'"

{- | The t'RequestContext' of a legacy-era request to an HTTP transport, from
its headers: all of them in 'request_http_headers', and the value of the
@MCP-Protocol-Version@ header (when present and valid UTF-8, as sent) in
'request_protocol_version'.  The client capabilities are not known, as the
HTTP transports have no sessions.  A modern-era request gets
'MCP.Server.Modern.modernRequestContext' instead, built from its @_meta@.
-}
httpRequestContext :: RequestHeaders -> RequestContext
httpRequestContext hdrs =
    legacyRequestContext
        { request_protocol_version =
            lookup "MCP-Protocol-Version" hdrs >>= either (const Nothing) Just . decodeUtf8'
        , request_http_headers = Just hdrs
        }

-- ---------------------------------------------------------------------------
-- Response helpers
-- ---------------------------------------------------------------------------

errorMessage :: RequestId -> Int -> Text -> Maybe Aeson.Value -> JSONRPCMessage
errorMessage req_id code msg err_data =
    ErrorMessage $ JSONRPCError rPC_VERSION req_id $ JSONRPCErrorInfo code msg err_data

-- | A single JSON-RPC message as an @application\/json@ body.
jsonResponse :: Status -> JSONRPCMessage -> MCPHTTPResponse
jsonResponse status msg =
    MCPHTTPResponse
        { mcp_http_status = status
        , mcp_http_response_headers = [(hContentType, "application/json")]
        , mcp_http_response_body = MCPHTTPBodyBytes (encode msg)
        }

-- | A JSON-RPC error for the given request as an @application\/json@ body.
jsonError :: Status -> RequestId -> JSONRPCErrorInfo -> MCPHTTPResponse
jsonError status req_id = jsonResponse status . ErrorMessage . JSONRPCError rPC_VERSION req_id

{- | A JSON-RPC error without an @id@ member, as revision @2026-07-28@ sends
it when the request's id could not be used (its schema makes @id@
optional for exactly that case).
-}
jsonErrorWithoutId :: Status -> JSONRPCErrorInfo -> MCPHTTPResponse
jsonErrorWithoutId status info =
    MCPHTTPResponse
        { mcp_http_status = status
        , mcp_http_response_headers = [(hContentType, "application/json")]
        , mcp_http_response_body =
            MCPHTTPBodyBytes $ encode $ object ["jsonrpc" .= rPC_VERSION, "error" .= info]
        }

emptyResponse :: Status -> ResponseHeaders -> MCPHTTPResponse
emptyResponse status hdrs = MCPHTTPResponse status hdrs MCPHTTPBodyEmpty

-- | @202 Accepted@, no body: a notification, response or error was accepted.
accepted :: MCPHTTPResponse
accepted = emptyResponse status202 []

-- | @405 Method Not Allowed@: only @POST@ is served.
methodNotAllowed :: MCPHTTPResponse
methodNotAllowed = emptyResponse status405 [("Allow", "POST")]

{- | @400 Bad Request@ with a JSON-RPC error body.  The error carries the
request's id when it is known, otherwise @null@.
-}
badRequest :: Int -> Text -> Maybe RequestId -> MCPHTTPResponse
badRequest code msg mb_id =
    MCPHTTPResponse
        { mcp_http_status = status400
        , mcp_http_response_headers = [(hContentType, "application/json")]
        , mcp_http_response_body =
            MCPHTTPBodyBytes $
                encode $
                    JSONRPCError rPC_VERSION (fromMaybe (RequestId Aeson.Null) mb_id) $
                        JSONRPCErrorInfo code msg Nothing
        }
