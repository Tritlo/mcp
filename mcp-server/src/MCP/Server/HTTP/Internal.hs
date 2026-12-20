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

The core implements the Streamable HTTP transport of MCP revision
@2025-06-18@:

* @POST@ with a JSON-RPC request: @200@, @Content-Type: text\/event-stream@,
  an SSE stream carrying the response (preceded by any server-to-client
  request a handler makes through 'ProcessClientInput').  Requests are not
  gated on @initialize@ (there are no sessions to tie it to).
* @POST@ with a JSON-RPC notification, or with a response or error that
  answers a pending server-to-client request: @202 Accepted@, no body.  A
  response or error that no request waits for: @400@ with JSON-RPC error
  @-32600@ and no id.
* A body that is not JSON: @400@ with JSON-RPC error @-32700@; JSON that is
  not a single JSON-RPC message, any message with a @jsonrpc@ version other
  than @2.0@, or a request with an invalid @id@: @400@ with JSON-RPC error
  @-32600@.
* A @Content-Type@ other than @application\/json@: @415@.  An @Accept@
  header that excludes @text\/event-stream@ on a request: @406@.
* Any method but @POST@: @405@ with @Allow: POST@ (no standalone SSE stream
  is offered on @GET@).
* An @Origin@ header rejected by 'mcp_origin_validator': @403@, no body.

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

    -- * WAI glue
    mcpHTTPApplication,
    mcpHTTPResponseToWai,
    renderSSEEvent,

    -- * SSE framing (Servant content type, kept for compatibility)
    JSONRPCFrame,
    JSONRPCEvent,
) where

import Control.Concurrent.MVar
import Control.Exception (finally, mask, uninterruptibleMask_)
import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.State.Lazy
import Data.Aeson (encode, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.IntMap qualified as IM
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import MCP.Server.Common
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
    | -- | A fixed body (e.g. a JSON-RPC error on @400@)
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
      ends.  Detecting that would need a wait timeout or keep-alive writes,
      which this module does not provide.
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
                 in loop stream

-- ---------------------------------------------------------------------------
-- Core request handler
-- ---------------------------------------------------------------------------

{- | Transport-agnostic HTTP request handler: decides status, headers and
body for one request to the MCP endpoint.

Checks, in this order: @Origin@ ('mcp_origin_validator', @403@), method
(@405@), @Content-Type@ (@415@), body (@400@), and for requests @Accept@
(@406@).  The body is read only after the first three checks have passed.
A notification is answered with @202@.  A response or error that matches a
pending server-to-client request (see 'ProcessClientInput') is answered with
@202@ and wakes the stream waiting for it; with an error, that stream ends
with 'clientInputErrorInfo' for the original request.  A request is processed with 'processMethod' and
answered with an SSE stream.  Authentication is not part of the core; the
authenticated transport checks it before calling here.

The HTTP transports have no sessions, so requests are not gated on
'mcp_server_initialized': a request is processed whether or not any client
has sent @initialize@ (see 'processMethod').  The flag is still set by
@initialize@ and still decides when @mcp_handler_init@ runs.
-}
handleMCPHTTPRequest ::
    MVar MCPServerState ->
    -- | Authenticated user, if available (see 'mcpHTTPApplication')
    Maybe MCPHandlerUser ->
    MCPHTTPRequest ->
    IO MCPHTTPResponse
handleMCPHTTPRequest state_var mb_user req@MCPHTTPRequest{..} = do
    validator <- mcp_origin_validator <$> readMVar state_var
    if originAllowed validator mcp_http_headers
        then handleAllowedRequest state_var mb_user req
        else return (emptyResponse status403 [])

{- | Whether an origin validator lets a request through: no validator, no
@Origin@ header, or a UTF-8 @Origin@ value the validator accepts.
-}
originAllowed :: Maybe (Text -> Bool) -> RequestHeaders -> Bool
originAllowed Nothing _ = True
originAllowed (Just allowed) hdrs =
    case lookup "Origin" hdrs of
        Nothing -> True
        Just raw -> either (const False) allowed (decodeUtf8' raw)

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
                return $ badRequest pARSE_ERROR ("Parse error: " <> T.pack err) Nothing
            Right json_value -> case Aeson.fromJSON json_value of
                Aeson.Error err ->
                    return $
                        badRequest
                            iNVALID_REQUEST
                            ("Invalid JSON-RPC message: " <> T.pack err)
                            Nothing
                Aeson.Success msg -> do
                    logDebug "[request] " (encode msg)
                    handleMessage msg
  where
    jsonContentType =
        case lookup hContentType mcp_http_headers of
            Nothing -> False
            Just ct -> isJust (Media.matchContent ["application" // "json"] ct)
    acceptsEventStream =
        isJust $
            Media.matchAccept ["text" // "event-stream"] $
                fromMaybe "*/*" (lookup hAccept mcp_http_headers)

    logDebug :: BSL.ByteString -> BSL.ByteString -> IO ()
    logDebug prefix body = do
        lvl <- mcp_log_level <$> readMVar state_var
        case lvl of
            Just level | level >= Debug -> BSL.putStrLn (prefix <> body)
            _ -> return ()

    handleMessage :: JSONRPCMessage -> IO MCPHTTPResponse
    handleMessage = \case
        -- Notifications are accepted and not processed further.
        NotificationMessage (JSONRPCNotification jsonrpc _ _)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | otherwise -> return accepted
        -- A client's answer to a server-to-client request, a result or an
        -- error, wakes the request waiting for it.
        ResponseMessage (JSONRPCResponse jsonrpc answer_id result)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | otherwise -> deliverAnswer answer_id (Right result)
        ErrorMessage (JSONRPCError jsonrpc answer_id err_info)
            | jsonrpc /= rPC_VERSION -> return invalidVersion
            | otherwise -> deliverAnswer answer_id (Left err_info)
        RequestMessage (JSONRPCRequest jsonrpc req_id method params)
            | jsonrpc /= rPC_VERSION ->
                return $
                    badRequest
                        iNVALID_REQUEST
                        ("Invalid jsonrpc version, must be '" <> rPC_VERSION <> "'")
                        (validId req_id)
            | not (isValidRequestId req_id) ->
                return $
                    badRequest
                        iNVALID_REQUEST
                        "Invalid request ID, must be string, number, or null"
                        Nothing
            | not acceptsEventStream -> return (emptyResponse status406 [])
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

    invalidVersion =
        badRequest
            iNVALID_REQUEST
            ("Invalid jsonrpc version, must be '" <> rPC_VERSION <> "'")
            Nothing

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
        res <-
            modifyMVar state_var $
                runWithCurrentUser (processMethod True method params)

        -- Log the response if debug level
        logDebug ("[response] " <> BSL.fromStrict (encodeUtf8 method) <> " -> ") $
            case res of
                ProcessSuccess val -> encode val
                ProcessRPCError code msg -> encode $ object ["error" .= msg, "code" .= code]
                ProcessServerError err -> encode $ object ["serverError" .= err]
                ProcessClientInput{} -> "client-input"

        -- Get the stream to return
        stream <- resultStream req_id res

        -- Finalize handler state after use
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
        return stream

    resultStream :: RequestId -> ProcessResult Aeson.Value -> IO MCPEventStream
    resultStream req_id = \case
        ProcessServerError err ->
            return $ EventYield (errorMessage req_id iNTERNAL_ERROR err) EventStop
        ProcessRPCError code msg ->
            return $ EventYield (errorMessage req_id code msg) EventStop
        ProcessSuccess response ->
            return $
                flip EventYield EventStop $
                    ResponseMessage $
                        JSONRPCResponse rPC_VERSION req_id (recurReplaceMeta $ toJSON response)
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
                                        result <-
                                            modifyMVar state_var $
                                                runWithCurrentUser $
                                                    runExceptT $
                                                        ci_cont ci_resp
                                        case result of
                                            Left err -> resultStream req_id (ProcessServerError err)
                                            Right response -> resultStream req_id response
                return (rest, release)

    request_context :: RequestContext
    request_context = httpRequestContext mcp_http_headers

    runWithCurrentUser :: StateT MCPServerState IO a -> MCPServerState -> IO (MCPServerState, a)
    runWithCurrentUser action cur_st = do
        let cur_st_with_user = cur_st{mcp_current_user = mb_user}
        (result, final_st) <- runStateT (withRequestContext request_context action) cur_st_with_user
        pure (final_st{mcp_current_user = Nothing}, result)

{- | The t'RequestContext' of a request to an HTTP transport, from its
headers: all of them in 'request_http_headers', and the value of the
@MCP-Protocol-Version@ header (when present and valid UTF-8, as sent) in
'request_protocol_version'.  Every request belongs to the 'LegacyEra'; the
client capabilities are not known, as the HTTP transports have no sessions.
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

errorMessage :: RequestId -> Int -> Text -> JSONRPCMessage
errorMessage req_id code msg =
    ErrorMessage $ JSONRPCError rPC_VERSION req_id $ JSONRPCErrorInfo code msg Nothing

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
