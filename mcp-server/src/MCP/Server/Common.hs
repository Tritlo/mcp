{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module:      MCP.Server.Common
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Transport-agnostic core of the MCP server.

This module provides the shared types, state management, request routing,
and tool framework used by both the HTTP and stdio transports.
-}
module MCP.Server.Common (
    -- * Processing results
    ProcessResult (..),

    -- * Server monad
    MCPServerT,

    -- * Handlers
    ProcessHandlers (..),
    defaultProcessHandlers,

    -- * Tool helpers
    ToolHandler (..),
    toolHandler,
    withToolHandlers,
    toolTextResult,
    toolTextError,

    -- * Error helpers
    rpcErrorWithData,
    resourceNotFound,
    requireClientCapabilities,
    missingClientCapabilities,

    -- * Server state
    MCPServerState (..),
    initMCPServerState,
    CachePolicy (..),
    defaultCachePolicy,

    -- * Origin policy
    OriginPolicy (..),
    loopbackOrigin,
    originAllowed,

    -- * Per-request authentication
    getCurrentUser,

    -- * Per-request context
    RequestContext (..),
    ProtocolEra (..),
    legacyRequestContext,
    getRequestContext,
    redactCredentialHeaders,
    withRequestContext,
    takeErrorData,
    withClearedErrorData,

    -- * HTTP header values
    requestHeaderValue,
    decodeHeaderValue,
    paramHeaderMismatch,
    headerAnnotationProblems,
    schemaHeaderAnnotationProblems,
    sanitizeHeaderAnnotations,
    quoteClientValue,

    -- * Type families
    MCPHandlerState,
    MCPHandlerUser,
    MCPAuth,

    -- * Core processing (transport-agnostic)
    processMethod,
    clientInputErrorInfo,
    newServerRequestId,
    recurReplaceMeta,
    legacyResultValue,
    isValidRequestId,

    -- * Re-exports
    module MCP.Protocol,
    module MCP.Types,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (MVar)
import Data.Kind (Type)
import Control.Monad.Except
import Control.Monad.State.Lazy
import Data.Aeson (Value, fromJSON, object, toJSON)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Char8 qualified as BSC
import Data.CaseInsensitive qualified as CI
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import MCP.Protocol
import MCP.Types
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient, encodeUtf8)
import Network.HTTP.Types (HeaderName, RequestHeaders)
import System.Entropy (getEntropy)

{- | Result of processing an MCP request.

Distinguishes between server errors, RPC protocol errors,
and successful responses.
-}
data ProcessResult a where
    -- | Internal server error
    ProcessServerError :: Text -> ProcessResult a
    -- | JSON-RPC error with code and message
    ProcessRPCError :: Int -> Text -> ProcessResult a
    -- | Successful result
    ProcessSuccess :: a -> ProcessResult a
    {- | Request additional information from the client before completing.

    This allows a handler to send a JSON-RPC request back to the client
    (e.g. @sampling\/createMessage@ or @elicitation\/create@) and resume
    processing once the client responds.

    Supported on both transports:

    * __HTTP__: the request is yielded as an SSE event; the server blocks
    (via 'MVar') until the client POSTs a matching response.  If the client
    answers with a JSON-RPC error instead, the continuation is not run and
    the request ends with 'clientInputErrorInfo'.  The pending entry is
    removed when the answer arrives, when the stream ends, or when the
    thread serving the stream receives an exception.  A client that
    disconnects silently while the server waits is not detected under
    Warp, so the entry and the waiting thread remain until an answer
    arrives; there is no wait timeout.
    * __Stdio__: the request is written to stdout and the response is read
    synchronously from stdin (blocks until the client responds).

    The id of the server-to-client request is drawn at random
    ('newServerRequestId'): a non-negative integer below @2^53@ from the
    operating system's cryptographically secure source, not a counter.  On
    the HTTP transports the id is the only thing that ties an answer to the
    waiting request: whoever @POST@s a response or error with that id
    answers it.  There is no check that the answer comes from the user (or
    the connection) the request was sent to; an authenticated user cannot
    guess another user's pending id, but anyone who learns it (from the SSE
    stream, a proxy or log that records it) can answer or cancel that
    request until the answer arrives.  An answer whose id matches no pending
    request gets @400@ and leaves every waiting request alone.

    This holds for requests of the 'LegacyEra' only.  Revision @2026-07-28@
    ('ModernEra') has no server-to-client requests; its replacement, multi
    round-trip requests (@InputRequiredResult@), is not supported yet.  A
    modern request whose handler returns 'ProcessClientInput' ends with
    @-32021@ when the client did not declare the capability the method
    needs (@sampling@, @elicitation@ or @roots@), and with @-32603@
    otherwise; the continuation is not run (see
    @clientInputUnsupported@ in "MCP.Server.Modern").
    -}
    ProcessClientInput ::
        -- | JSON-RPC method name for the client request
        Text ->
        -- | Parameters for the client request
        Aeson.Value ->
        -- | Continuation that receives the client's response
        (Aeson.Value -> MCPServerT (ProcessResult a)) ->
        ProcessResult a

instance Functor ProcessResult where
    fmap f (ProcessSuccess a) = ProcessSuccess (f a)
    fmap _ (ProcessServerError err) = ProcessServerError err
    fmap _ (ProcessRPCError code msg) = ProcessRPCError code msg
    fmap f (ProcessClientInput mthd param cont) =
        ProcessClientInput mthd param $ \res -> do
            result <- cont res
            return $ fmap f result

{- | Monad transformer for MCP server operations.

Provides access to the MCP server state and IO operations,
with the state available to the handlers.
-}
type MCPServerT a = ExceptT Text (StateT MCPServerState IO) a

{- | Handlers for MCP protocol methods.

Each handler is optional, allowing servers to implement only
the capabilities they need. Handlers run in the MCPServerT monad
with access to server state and IO.

Start from 'defaultProcessHandlers' and set the handlers you need with a
record update, so that code keeps compiling when fields are added.
-}
data ProcessHandlers
    = ProcessHandlers
    { listResourcesHandler :: Maybe (ListResourcesParams -> MCPServerT (ProcessResult ListResourcesResult))
    -- ^ List available resources
    , readResourceHandler :: Maybe (ReadResourceParams -> MCPServerT (ProcessResult ReadResourceResult))
    -- ^ Read a specific resource
    , listToolsHandler :: Maybe (ListToolsParams -> MCPServerT (ProcessResult ListToolsResult))
    -- ^ List available tools
    , callToolHandler :: Maybe (CallToolParams -> MCPServerT (ProcessResult CallToolResult))
    -- ^ Execute a tool
    , listPromptsHandler :: Maybe (ListPromptsParams -> MCPServerT (ProcessResult ListPromptsResult))
    -- ^ List prompt templates
    , getPromptHandler :: Maybe (GetPromptParams -> MCPServerT (ProcessResult GetPromptResult))
    -- ^ Get a specific prompt
    , listResourceTemplatesHandler ::
        Maybe (ListResourceTemplatesParams -> MCPServerT (ProcessResult ListResourceTemplatesResult))
    -- ^ List resource templates
    , completeHandler :: Maybe (CompleteParams -> MCPServerT (ProcessResult CompleteResult))
    -- ^ Provide completions
    , subscribeHandler :: Maybe (SubscribeParams -> MCPServerT (ProcessResult Result))
    -- ^ Subscribe to resource updates
    , unsubscribeHandler :: Maybe (UnsubscribeParams -> MCPServerT (ProcessResult Result))
    -- ^ Unsubscribe from resource updates
    , fallbackHandler ::
        Maybe (Text -> Aeson.Value -> MCPServerT (Maybe (ProcessResult Aeson.Value)))
    {- ^ Catch-all for requests the library has no handler for.  It receives
    the method name and the request's raw @params@ ('Aeson.Null' when the
    request has none), and returns @'Just' result@ to answer the request, or
    'Nothing' to decline.

    It is consulted for

    * methods the library does not know, e.g. the methods of MCP extensions
      such as @skills\/list@, @resources\/directory\/read@ or @tasks\/get@;
    * built-in methods whose own handler in this record is 'Nothing', e.g.
      @resources\/read@ without a 'readResourceHandler'.  It then gets the
      raw params, before the library parses them.

    It is never consulted for a built-in method whose handler is set, nor
    for @initialize@, @ping@ and @logging\/setLevel@, which the library
    always answers itself, nor for @server\/discover@ and
    @subscriptions\/listen@ in a modern request.  In a modern request
    ('ModernEra') the methods revision @2026-07-28@ removed are answered
    with @-32601@ before it is consulted.  On the stdio transport the
    initialization gate applies first to legacy requests: before
    @initialize@ it is not consulted (see 'processMethod').

    When it declines, the request is answered as if there were no fallback:
    @-32601@ (method not found), or, for a built-in method with invalid
    params, @-32602@.  A 'Left' from 'MCPServerT' (e.g. 'throwError') is
    answered with @-32603@ like any handler's.  Its result goes through the
    same post-processing as the built-in results: in the 'LegacyEra' the
    @_meta@ objects of a result are flattened by 'recurReplaceMeta'; in the
    'ModernEra' @_meta@ is kept, and @resultType@, the caching hints (for
    the cacheable methods, from 'mcp_cache_policy') and the server info are
    added only where the result does not set them.  As its result is raw
    JSON, an extension method can answer with its own @ttlMs@,
    @cacheScope@ or @resultType@ (e.g. @\"task\"@); the typed results of the
    other handlers have no such fields.  It may
    return 'ProcessClientInput' (legacy era only, see there).
    'getCurrentUser' and 'getRequestContext' work as in any handler; the
    request context tells the era and, in the modern era, the client's
    capabilities, @extensions@ included.

    'defaultProcessHandlers' leaves it 'Nothing'.
    -}
    }

-- | A ToolHandler, including the name, description, and input schema.
data ToolHandler = ToolHandler
    { tool_name :: Text
    , tool_description :: Maybe Text
    , tool_title :: Maybe Text
    , tool_input :: InputSchema
    , tool_output :: Maybe InputSchema
    , tool_annotations :: Maybe ToolAnnotations
    , tool_meta :: Maybe Metadata
    , tool_handler :: Maybe (Map Text Value) -> MCPServerT (ProcessResult CallToolResult)
    }

-- | Construct a tool handler with the required fields
toolHandler ::
    Text ->
    Maybe Text ->
    InputSchema ->
    (Maybe (Map Text Value) -> MCPServerT (ProcessResult CallToolResult)) ->
    ToolHandler
toolHandler name desc input handler =
    ToolHandler
        { tool_name = name
        , tool_description = desc
        , tool_title = Nothing
        , tool_input = input
        , tool_output = Nothing
        , tool_annotations = Nothing
        , tool_meta = Nothing
        , tool_handler = handler
        }

{- | Create the raw process handlers from a list of tool handlers.

In a modern request on HTTP, a tool whose input schema marks parameters
with @x-mcp-header@ has its @Mcp-Param-*@ headers checked against the
call's arguments first ('paramHeaderMismatch'); a mismatch is answered with
@-32020@ ('hEADER_MISMATCH', HTTP @400@).  Tools without such parameters
are not affected.  Invalid annotations (see 'headerAnnotationProblems') are
neither enforced nor published: the listed schema leaves them out, so a
client does not reject the tool and the tool stays callable.

The resulting @tools\/list@ handler lists the tools in the order given
(a deterministic order, as revision @2026-07-28@ asks), all on one page; as
it never issues a cursor, a request with a @cursor@ gets @-32602@ (invalid
params), the code both revisions use for an invalid cursor.  The @tools\/call@
handler answers a call to a tool name that is not in the list with JSON-RPC
error @-32602@ ('iNVALID_PARAMS'), as both revisions do.  A call that omits
arguments listed as @required@ in the tool's input schema is answered
according to the request's era (see 'getRequestContext'):

* 'LegacyEra' (and no request context, e.g. a direct 'processMethod'
  call): JSON-RPC error @-32602@, as before.
* 'ModernEra': a tool result with @isError: true@ and a text block naming
  the missing arguments, the way revision @2026-07-28@ reports input
  validation errors (a \"tool execution error\" the model can correct).
-}
withToolHandlers :: [ToolHandler] -> ProcessHandlers -> ProcessHandlers
withToolHandlers ths ph =
    ph
        { listToolsHandler = Just list_handler
        , callToolHandler = Just call_handler
        }
  where
    tool_handler_to_tool :: ToolHandler -> Tool
    tool_handler_to_tool ToolHandler{..} =
        Tool
            { name = tool_name
            , description = tool_description
            , title = tool_title
            , inputSchema = sanitizeHeaderAnnotations tool_input
            , outputSchema = tool_output
            , annotations = tool_annotations
            , _meta = tool_meta
            }
    -- The list is never paginated, so no cursor is ever issued: any cursor
    -- a client sends is invalid.
    list_handler ListToolsParams{cursor = Just _} =
        return $
            ProcessRPCError
                iNVALID_PARAMS
                "Invalid cursor: this server does not paginate tools/list"
    list_handler _ =
        return $
            ProcessSuccess $
                ListToolsResult
                    { tools = fmap tool_handler_to_tool ths
                    , nextCursor = Nothing
                    , _meta = Nothing
                    }
    tool_map :: Map Text ToolHandler
    tool_map = Map.fromList $ fmap (\th -> (tool_name th, th)) ths

    missing_required :: Set Text -> MCPServerT (ProcessResult CallToolResult)
    missing_required reqs = do
        let msg = "Missing required arguments: " <> T.intercalate ", " (Set.toList reqs)
        era <- maybe LegacyEra request_era <$> getRequestContext
        return $ case era of
            LegacyEra -> ProcessRPCError iNVALID_PARAMS msg
            ModernEra -> ProcessSuccess (toolTextError msg)

    call_handler :: CallToolParams -> MCPServerT (ProcessResult CallToolResult)
    call_handler CallToolParams{name = t_name, arguments = args} =
        case Map.lookup t_name tool_map of
            -- Both revisions answer an unknown tool name with "invalid
            -- params": the method exists, its argument does not.
            Nothing ->
                return $ ProcessRPCError iNVALID_PARAMS ("Tool not found: " <> t_name)
            Just th -> do
                ctx <- getRequestContext
                case ctx of
                    -- Parameters marked with x-mcp-header (2026-07-28, HTTP)
                    Just RequestContext{request_era = ModernEra, request_http_headers = Just hdrs}
                        | schema <- sanitizeHeaderAnnotations (tool_input th)
                        , Just why <- paramHeaderMismatch schema args hdrs ->
                            return $ ProcessRPCError hEADER_MISMATCH ("Header mismatch: " <> why)
                    _ -> checked th args

    checked :: ToolHandler -> Maybe (Map Text Value) -> MCPServerT (ProcessResult CallToolResult)
    checked
        ToolHandler{tool_input = InputSchema{required = required}, tool_handler = handler}
        args =
        -- Handle missing arguments
        case (args, required) of
            (_, Nothing) -> handler args
            (Nothing, Just req) | not $ null req -> missing_required (Set.fromList req)
            (Nothing, Just _) -> handler args
            (Just provided, Just req)
                | p_keys <- Map.keysSet provided
                , missing <- Set.fromList req Set.\\ p_keys
                , not (Set.null missing) ->
                    missing_required missing
            (Just _provided, _) -> handler args

-- | A tool result containing text content.
toolTextResult :: [Text] -> CallToolResult
toolTextResult res =
    CallToolResult
        { content = map toTContent res
        , isError = Just False
        , _meta = Nothing
        , structuredContent = Nothing
        }
  where
    toTContent :: Text -> ContentBlock
    toTContent =
        TextBlock . \t -> TextContent{textType = "text", text = t, annotations = Nothing, _meta = Nothing}

-- | A tool result containing text content.
toolTextError :: Text -> CallToolResult
toolTextError err =
    CallToolResult
        { content = [TextBlock $ TextContent{textType = "text", text = err, annotations = Nothing, _meta = Nothing}]
        , isError = Just True
        , _meta = Nothing
        , structuredContent = Nothing
        }

{- | Default process handlers with no implementations.

Use this as a starting point and override specific handlers
as needed for your MCP server implementation.
-}
defaultProcessHandlers :: ProcessHandlers
defaultProcessHandlers =
    ProcessHandlers
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing
        Nothing

{- | Initialize MCP server state with given options and capabilities.

Creates a new server state with:
* The initial handler state
* Server capabilities declaration
* Implementation metadata
* Optional instructions for clients
* Custom process handlers

Everything else starts empty (no client capabilities, no request context);
in particular 'mcp_origin_policy' is 'OriginRejectAll' (a request that
carries an @Origin@ header is refused), and the caching hints of revision
@2026-07-28@ are @ttlMs: 0@ and @cacheScope: \"private\"@ for every method
('mcp_cache_policy' is @const 'defaultCachePolicy'@).  Set further fields
with a record update, e.g.
@(initMCPServerState ...){mcp_origin_policy = OriginAllow loopbackOrigin}@
or @(initMCPServerState ...){mcp_cache_policy = const (CachePolicy 300000 CachePublic)}@.
-}
initMCPServerState ::
    -- | Initial handler state
    MCPHandlerState ->
    -- | Initialize handler state when the client sends @initialize@
    Maybe (MCPHandlerUser -> MCPHandlerState -> IO MCPHandlerState) ->
    -- | Finalize handler state after each request
    Maybe (MCPHandlerState -> IO MCPHandlerState) ->
    -- | Server capabilities to advertise to clients
    ServerCapabilities ->
    -- | Server name and version metadata
    Implementation ->
    -- | Optional instructions for clients
    Maybe Text ->
    -- | Handlers for MCP methods
    ProcessHandlers ->
    MCPServerState
initMCPServerState init_state handler_init handler_finalize server_caps impl instructions handlers =
    MCPServerState
        { mcp_server_initialized = False
        , mcp_handler_state = init_state
        , mcp_current_user = Nothing
        , mcp_handler_init = handler_init
        , mcp_handler_finalize = handler_finalize
        , mcp_client_capabilities = Nothing
        , mcp_request_context = Nothing
        , mcp_log_level = Just Warning
        , mcp_pending_responses = IM.empty
        , mcp_server_capabilities = server_caps
        , mcp_implementation = impl
        , mcp_instructions = instructions
        , mcp_process_handlers = handlers
        , mcp_origin_policy = OriginRejectAll
        , mcp_cache_policy = const defaultCachePolicy
        , mcp_error_data = Nothing
        , mcp_listen_max_lifetime_ms = Just 1800000
        }

{- | The caching hints of one method's results (revision @2026-07-28@), see
'mcp_cache_policy'.
-}
data CachePolicy = CachePolicy
    { cache_ttl_ms :: Int
    -- ^ @ttlMs@: how long, in milliseconds, a client may consider the result
    -- fresh (negative values are sent as @0@)
    , cache_scope :: CacheScope
    -- ^ @cacheScope@: who may cache it; 'CachePublic' only when the result
    -- is the same for every user
    }
    deriving (Show, Eq)

{- | @ttlMs: 0@ (\"immediately stale\") and @cacheScope: \"private\"@: what
clients assume for a server that sends no hints.  The library cannot know
how often an application's lists and resources change and cannot notify
clients when they do, and a private scope keeps caches from being shared
across authorization contexts.
-}
defaultCachePolicy :: CachePolicy
defaultCachePolicy = CachePolicy{cache_ttl_ms = 0, cache_scope = CachePrivate}

{- | Which @Origin@ header values the HTTP transports accept.  Browsers send
@Origin@ with every cross-origin request (and with @POST@ requests in
general); other clients usually do not, and requests without the header
are never affected by the policy.  A rejected request is answered with
@403 Forbidden@ before its body is read.

A comparison with the request's own @Host@ header is no defence against DNS
rebinding (the browser sends the attacker's host name in both), so it is not
offered.
-}
data OriginPolicy
    = {- | Refuse every request that carries an @Origin@ header (the default
      of 'initMCPServerState').  Right for servers that only non-browser
      clients use.
      -}
      OriginRejectAll
    | {- | Accept the origins the predicate accepts, compared as sent (e.g.
      @https:\/\/app.example.com@ or @null@); an @Origin@ that is not valid
      UTF-8 is refused.  For a server on this machine, 'loopbackOrigin'.
      -}
      OriginAllow (Text -> Bool)
    | {- | Accept every origin: the behaviour before 'OriginPolicy' existed.
      Defensible only when every request must carry credentials a browser
      does not attach on its own (e.g. a bearer token in @Authorization@,
      no cookies or other ambient credentials), so that a page from
      another origin cannot make an authenticated request.
      -}
      OriginAllowAny

{- | Whether an @Origin@ value names this machine: scheme @http@ or
@https@, host @localhost@, @127.0.0.1@ or @[::1]@, any port or none, and
nothing after it, e.g. @http:\/\/localhost:5173@.  Use it as
@'OriginAllow' loopbackOrigin@ for a server that only serves browsers on
the same machine.
-}
loopbackOrigin :: Text -> Bool
loopbackOrigin origin =
    case T.stripPrefix "http://" origin <|> T.stripPrefix "https://" origin of
        Nothing -> False
        Just host_port ->
            let host
                    | "[::1]" `T.isPrefixOf` host_port = "[::1]"
                    | otherwise = T.takeWhile (/= ':') host_port
                rest = T.drop (T.length host) host_port
             in host `elem` ["localhost", "127.0.0.1", "[::1]"]
                    && ( T.null rest
                            || ( ":" `T.isPrefixOf` rest
                                    && T.length rest > 1
                                    && T.all (`elem` ['0' .. '9']) (T.drop 1 rest)
                               )
                       )

{- | Whether a policy lets a request with these headers through: every
@Origin@ header it carries (usually none or one) must be accepted.
-}
originAllowed :: OriginPolicy -> RequestHeaders -> Bool
originAllowed policy hdrs = all allowed [v | (n, v) <- hdrs, n == "Origin"]
  where
    allowed raw = case policy of
        OriginAllowAny -> True
        OriginRejectAll -> False
        OriginAllow ok -> either (const False) ok (decodeUtf8' raw)

{- | Read the authenticated user associated with the request currently being
processed.

This reflects the @servant-auth@ result attached to the in-flight HTTP request
(authenticated transport, t'MCP.Server.HTTP.MCPAPI') and is set per request
before each handler runs.  It is the recommended way to derive identity
inside a handler, unlike the one-shot
'mcp_handler_init' hook, which only fires on the first @initialize@ call to
the server-process-wide singleton state and is unsafe for multi-tenant
deployments.

Returns 'Nothing' under transports that do not perform per-request auth
(stdio, @simpleHttpApp@).
-}
getCurrentUser :: MCPServerT (Maybe MCPHandlerUser)
getCurrentUser = gets mcp_current_user

{- | The generation of the MCP protocol a request belongs to.

The revisions up to @2025-11-25@ are session based: the client sends
@initialize@ once, and the protocol version and client capabilities agreed
there hold for every later request.  From @2026-07-28@ on, the protocol is
stateless: there is no @initialize@, and every request carries the protocol
version, the client capabilities and the log level in its @_meta@.

The server serves both on the same endpoint and tells them apart per
request (see @requestEra@ in "MCP.Server.Modern").
-}
data ProtocolEra
    = -- | A request of a session-based revision (@2025-11-25@ and earlier).
      LegacyEra
    | -- | A request of a stateless revision (@2026-07-28@ and later).
      ModernEra
    deriving (Show, Eq, Ord, Enum, Bounded)

{- | Facts about the request currently being processed, for handlers to read
with 'getRequestContext'.

A field is 'Nothing' when the transport does not know the fact for this
request.  What the transports fill in:

* __HTTP__ (both transports in "MCP.Server.HTTP"): 'request_http_headers'
  always; 'request_protocol_version' from the @MCP-Protocol-Version@ request
  header when present (as sent, not validated).  The client capabilities
  are not known: HTTP has no sessions to remember the ones a client sent
  with @initialize@.
* __stdio__ ('MCP.Server.Stdio.serveStdio'): once the client has sent
  @initialize@, the protocol version the server answered it with, and the
  client capabilities it carried (typed and raw).  No HTTP headers.

For a 'ModernEra' request (revision @2026-07-28@, on HTTP and stdio) the
protocol version, the client capabilities (typed when they decode, raw
always) and the log level come from the request's own @_meta@, whatever
other requests sent before; 'request_http_headers' is set on HTTP.
-}
data RequestContext = RequestContext
    { request_era :: ProtocolEra
    -- ^ The protocol generation the request belongs to
    , request_protocol_version :: Maybe Text
    -- ^ The protocol version in effect for the request, if known
    , request_client_capabilities :: Maybe ClientCapabilities
    {- ^ The client's capabilities, if known and decodable.  In the
    'LegacyEra' both capability fields come from @initialize@, which is
    rejected when its capabilities do not decode, so they are either both
    set or both 'Nothing'.  For requests whose capabilities arrive with the
    request itself ('ModernEra', in @_meta@), this is 'Nothing' when they do
    not decode as t'ClientCapabilities' while
    'request_client_capabilities_raw' still holds them.
    -}
    , request_client_capabilities_raw :: Maybe Aeson.Value
    {- ^ The client's capabilities exactly as the client sent them, if known.
    Use it for members t'ClientCapabilities' does not model, e.g.
    @elicitation.url@ or @sampling.tools@.
    -}
    , request_log_level :: Maybe LoggingLevel
    {- ^ The log level the request asks for in
    @_meta[\"io.modelcontextprotocol\/logLevel\"]@, if any ('ModernEra').
    Always 'Nothing' in the 'LegacyEra', where the client sets the level for
    the whole session with @logging\/setLevel@, which is kept in
    'mcp_log_level'.
    -}
    , request_http_headers :: Maybe RequestHeaders
    {- ^ All headers of the HTTP request, unfiltered; 'Nothing' on the stdio
    transport.  The list contains credentials, e.g. the @Authorization@
    header with the bearer token on the authenticated transport, and
    cookies.  Do not log it as it is: the t'Show' instance of
    t'RequestContext' redacts credential-bearing headers (see
    'redactCredentialHeaders'), the list itself does not.  That redaction
    is best-effort, by header name; an application that receives
    credentials under other header names must not rely on it.
    -}
    }
    deriving (Eq)

{- | Like a derived instance, except that the values of credential-bearing
headers in 'request_http_headers' are replaced by @\"<redacted>\"@ (see
'redactCredentialHeaders'), so that logging @show ctx@ does not leak tokens.
-}
instance Show RequestContext where
    showsPrec d ctx =
        showParen (d >= 11) $
            showString "RequestContext {request_era = "
                . showsPrec 0 (request_era ctx)
                . showString ", request_protocol_version = "
                . showsPrec 0 (request_protocol_version ctx)
                . showString ", request_client_capabilities = "
                . showsPrec 0 (request_client_capabilities ctx)
                . showString ", request_client_capabilities_raw = "
                . showsPrec 0 (request_client_capabilities_raw ctx)
                . showString ", request_log_level = "
                . showsPrec 0 (request_log_level ctx)
                . showString ", request_http_headers = "
                . showsPrec 0 (redactCredentialHeaders <$> request_http_headers ctx)
                . showString "}"

{- | Replace the value of every credential-bearing header by
@\"<redacted>\"@, keeping the header names and order.  A header counts as
credential-bearing when its name, compared case-insensitively, contains
@auth@, @token@, @secret@, @session@, @cookie@, @password@, @credential@,
@apikey@ or @api-key@, or ends in @-key@.  This covers e.g.
@Authorization@, @Proxy-Authorization@, @X-Forwarded-Authorization@,
@Cookie@, @X-Session-Id@ and @X-Client-Key@, and redacts some harmless
headers too.

The redaction is best-effort, by header name only: an application that
receives credentials under other header names must not rely on it, and
must filter those headers itself before logging them.

Use it before logging headers, e.g. those in 'request_http_headers'.
-}
redactCredentialHeaders :: RequestHeaders -> RequestHeaders
redactCredentialHeaders = map redact
  where
    redact (name, value)
        | isCredential (CI.foldedCase name) = (name, "<redacted>")
        | otherwise = (name, value)
    isCredential n =
        any (`BS.isInfixOf` n) credentialWords || "-key" `BS.isSuffixOf` n
    credentialWords =
        [ "auth"
        , "token"
        , "secret"
        , "session"
        , "cookie"
        , "password"
        , "credential"
        , "apikey"
        , "api-key"
        ]

{- | A 'LegacyEra' context in which nothing is known.  The transports start
from it; applications that call 'processMethod' directly (for example in
tests) can use it with 'withRequestContext', e.g.
@withRequestContext legacyRequestContext{request_protocol_version = Just \"2025-06-18\"}@.
-}
legacyRequestContext :: RequestContext
legacyRequestContext =
    RequestContext
        { request_era = LegacyEra
        , request_protocol_version = Nothing
        , request_client_capabilities = Nothing
        , request_client_capabilities_raw = Nothing
        , request_log_level = Nothing
        , request_http_headers = Nothing
        }

{- | Read the context of the request currently being processed: era,
protocol version, client capabilities, log level and HTTP headers, see the
type t'RequestContext'.

Like 'getCurrentUser' it is set by the transports before each handler runs
(including the continuation of a 'ProcessClientInput') and cleared
afterwards.  Returns 'Nothing' when no transport set it, e.g. when
'processMethod' is called directly without 'withRequestContext'.
-}
getRequestContext :: MCPServerT (Maybe RequestContext)
getRequestContext = gets mcp_request_context

{- | Run an action with 'mcp_request_context' set to the given context, and
restore the previous value afterwards.  The transports call it around every
handler run, with no context set before, so the context is 'Nothing' again
after each request.  It is exported for applications that call
'processMethod' directly, also from inside a handler (with 'lift'), where
the handler's own context is back in effect once the inner call returns.

A handler failure ('Left' in 'MCPServerT', a JSON-RPC error) is part of the
action's result, so the previous value is restored then too.  If the action
throws an exception, the state it changed is lost with it (as with any
action of the type t'StateT' over t'IO'), so the caller's state, with its own context,
stays in effect.
-}
withRequestContext :: RequestContext -> StateT MCPServerState IO a -> StateT MCPServerState IO a
withRequestContext ctx action = do
    previous <- gets mcp_request_context
    modify $ \st -> st{mcp_request_context = Just ctx}
    res <- action
    modify $ \st -> st{mcp_request_context = previous}
    return res

{- | The value of a request header, for the request-metadata headers of
revision @2026-07-28@ (@MCP-Protocol-Version@, @Mcp-Method@, @Mcp-Name@,
@Mcp-Param-*@).  The name is compared case-insensitively.  Every occurrence
of the header is decoded with 'decodeHeaderValue'; the result is

* @'Right' 'Nothing'@ when the header is absent;
* @'Right' ('Just' value)@ when every occurrence decodes to the same value;
* 'Left' with what is wrong when an occurrence is malformed, or when the
  header occurs more than once with different values: an intermediary that
  reads another occurrence (or the comma-joined list) than the server would
  otherwise route on a value the server never checked.
-}
requestHeaderValue :: Bool -> HeaderName -> RequestHeaders -> Either Text (Maybe Text)
requestHeaderValue encoded name hdrs =
    case [v | (n, v) <- hdrs, n == name] of
        [] -> Right Nothing
        raws -> do
            vals <- traverse decodeOne raws
            case vals of
                (v : rest)
                    | all (== v) rest -> Right (Just v)
                    | otherwise ->
                        Left (name_text <> " header occurs more than once with different values")
                [] -> Right Nothing
  where
    name_text = decodeUtf8Lenient (CI.original name)
    decodeOne raw =
        either (\why -> Left (name_text <> " header " <> why)) Right (decodeHeaderValue encoded raw)

{- | The value of a request header as text, after removing surrounding
spaces and tabs.  It must consist of visible ASCII characters, spaces and
tabs.  When the 'Bool' is 'True' and the value is written in the Base64
sentinel form of revision @2026-07-28@, @=?base64?{Base64}?=@ (markers
lowercase, as sent), the Base64 part is decoded (it must be valid, padded
Base64 of UTF-8 text).  'Left' says what is wrong.
-}
decodeHeaderValue :: Bool -> BS.ByteString -> Either Text Text
decodeHeaderValue encoded raw0
    | not (BS.all allowed raw) = Left "contains invalid characters"
    | encoded
    , Just inner <- BS.stripPrefix "=?base64?" raw >>= BS.stripSuffix "?=" =
        case Base64.decode inner of
            Left _ -> Left "is not valid Base64"
            Right bytes -> either (const (Left "is not valid UTF-8")) Right (decodeUtf8' bytes)
    | otherwise = either (const (Left "is not valid UTF-8")) Right (decodeUtf8' raw)
  where
    raw = BSC.dropWhileEnd isOWS (BSC.dropWhile isOWS raw0)
    isOWS c = c == ' ' || c == '\t'
    allowed c = (c >= 0x20 && c <= 0x7e) || c == 0x09

{- | Check the @Mcp-Param-{Name}@ headers of a @tools\/call@ request of
revision @2026-07-28@ against the call's arguments, for the parameters the
tool's input schema marks with @x-mcp-header@, as the Streamable HTTP
transport requires of a server that declares such parameters.  'Nothing'
when they match; otherwise what is wrong (answered with @-32020@).

* The annotated parameters are the properties, reachable from the schema
  root through @properties@ keys only, whose schema has a valid
  @x-mcp-header@ member (see 'headerAnnotationProblems'; invalid ones are
  ignored); its value names the header @Mcp-Param-{value}@ (compared
  case-insensitively).
* When the argument at that path is present and not @null@, the header
  must be present; when it is absent or @null@, the header must be absent
  too (a header without a body value cannot match it).
* Header values are decoded as in 'requestHeaderValue': surrounding
  whitespace removed, invalid characters rejected, the Base64 sentinel form
  @=?base64?...?=@ decoded, repeated headers with different values
  rejected.
* A string argument must equal the header value; an integer (any JSON
  number) must equal it numerically (@42@ and @42.0@ match); a boolean must
  be written @true@ or @false@.  Other argument types never match.

'withToolHandlers' calls it for every modern @tools\/call@ on HTTP; an
application with its own @tools\/call@ handler and annotated tools calls
it with the request's headers (from 'getRequestContext').  Headers of
parameters the schema does not annotate are ignored.
-}
paramHeaderMismatch :: InputSchema -> Maybe (Map Text Value) -> RequestHeaders -> Maybe Text
paramHeaderMismatch schema args hdrs =
    firstJust (map check (fst (headerAnnotations schema)))
  where
    toObject :: Map Text Value -> Aeson.Object
    toObject m = KM.fromList [(Key.fromText k, v) | (k, v) <- Map.toList m]

    argsObject = Aeson.Object (maybe KM.empty toObject args)

    valueAt :: [Text] -> Value -> Maybe Value
    valueAt [] v = Just v
    valueAt (k : ks) (Aeson.Object o) = KM.lookup (Key.fromText k) o >>= valueAt ks
    valueAt _ _ = Nothing

    check (header, path) =
        let header_name = "Mcp-Param-" <> header
            body = case valueAt path argsObject of
                Just Aeson.Null -> Nothing
                other -> other
         in case (requestHeaderValue True (CI.mk (encodeUtf8 header_name)) hdrs, body) of
                (Left why, _) -> Just why
                (Right Nothing, Nothing) -> Nothing
                (Right Nothing, Just _) -> Just ("required header " <> header_name <> " is missing")
                (Right (Just _), Nothing) ->
                    Just (header_name <> " header is present but the argument it mirrors is not")
                (Right (Just hv), Just bv)
                    | matches hv bv -> Nothing
                    | otherwise ->
                        Just
                            ( header_name <> " header value '" <> quoteClientValue hv
                                <> "' does not match the argument"
                            )

    matches hv = \case
        Aeson.String t -> hv == t
        Aeson.Bool b -> hv == (if b then "true" else "false")
        Aeson.Number n -> case Aeson.decodeStrict (encodeUtf8 hv) of
            Just (Aeson.Number m) -> m == n
            _ -> False
        _ -> False

    firstJust = foldr (\x acc -> maybe acc Just x) Nothing

{- | A value a client sent, shortened for an error message: at most 64
characters, followed by an ellipsis when cut, so that a long header or body
value is not echoed back in full.
-}
quoteClientValue :: Text -> Text
quoteClientValue t
    | T.length t <= 64 = t
    | otherwise = T.take 64 t <> "\8230"

{- | The @x-mcp-header@ annotations of a tool's input schema: the valid ones
(header name and the property path, through @properties@ keys only) and a
description of each invalid one.  An annotation is valid when it

* is a string that is an HTTP field-name token (@1*tchar@, RFC 9110),
  which excludes empty values, spaces and control characters;
* is on a property whose schema has @type@ @integer@, @string@ or
  @boolean@ (@number@, arrays, objects and properties without a @type@ are
  not allowed);
* is reachable from the root through @properties@ keys only (not under
  @items@, a composition or conditional keyword, @$defs@, ...);
* differs in more than letter case from every other annotation of the
  schema that passes the checks above (all annotations of a group that
  differs only in case are invalid; one that is invalid anyway does not
  count).
-}
headerAnnotations :: InputSchema -> ([(Text, [Text])], [Text])
headerAnnotations InputSchema{properties = props} =
    (valid, problems)
  where
    root = maybe [] Map.toList props
    reachable = concat [fromProperty [k] v | (k, v) <- root]
    unreachable = concat [inSubschemas [k] v | (k, v) <- root]

    fromProperty :: [Text] -> Value -> [(Value, [Text], Maybe Text)]
    fromProperty path (Aeson.Object o) =
        [ (h, path, typeOf o) | Just h <- [KM.lookup "x-mcp-header" o]]
            ++ case KM.lookup "properties" o of
                Just (Aeson.Object sub) ->
                    concat [fromProperty (path ++ [Key.toText k]) v | (k, v) <- KM.toList sub]
                _ -> []
    fromProperty _ _ = []

    typeOf o = case KM.lookup "type" o of
        Just (Aeson.String t) -> Just t
        _ -> Nothing

    -- Annotations below a property's other subschemas: never reachable.
    inSubschemas :: [Text] -> Value -> [[Text]]
    inSubschemas path (Aeson.Object o) =
        concat
            [ case KM.lookup "properties" o of
                Just (Aeson.Object sub) ->
                    concat [inSubschemas (path ++ [Key.toText k]) v | (k, v) <- KM.toList sub]
                _ -> []
            , concat
                [ anywhere (path ++ [Key.toText k]) v
                | (k, v) <- KM.toList o
                , Key.toText k `elem` subschemaKeys
                ]
            ]
    inSubschemas _ _ = []

    anywhere :: [Text] -> Value -> [[Text]]
    anywhere path = \case
        Aeson.Object o ->
            [path | KM.member "x-mcp-header" o]
                ++ concat
                    [ anywhere (path ++ [Key.toText k]) v
                    | (k, v) <- KM.toList o
                    , Key.toText k /= "x-mcp-header"
                    ]
        Aeson.Array a -> concat [anywhere path v | v <- foldr (:) [] a]
        _ -> []

    named = [(h, path, ty) | (Aeson.String h, path, ty) <- reachable]
    notString = [path | (v, path, _) <- reachable, not (isString v)]
    isString = \case
        Aeson.String _ -> True
        _ -> False
    folded h = T.toLower h
    -- Only annotations that pass the other checks can collide: an
    -- annotation that is invalid anyway does not invalidate a valid one.
    duplicated h =
        length [() | a@(h', _, _) <- named, basicProblem a == Nothing, folded h' == folded h] > 1

    problemOf a@(h, path, _)
        | Just p <- basicProblem a = Just p
        | duplicated h =
            Just
                ( "x-mcp-header '" <> h <> "' of " <> showPath path
                    <> " differs from another annotation only in case"
                )
        | otherwise = Nothing

    basicProblem (h, path, ty)
        | T.null h || not (T.all tchar h) =
            Just
                ( "x-mcp-header '" <> quoteClientValue h <> "' of " <> showPath path
                    <> " is not an HTTP field-name token"
                )
        | ty `notElem` map Just ["integer", "string", "boolean"] =
            Just
                ( "x-mcp-header '" <> h <> "' of " <> showPath path <> " is on a parameter of type "
                    <> maybe "(none)" id' ty
                    <> "; only integer, string and boolean are allowed"
                )
        | otherwise = Nothing
    id' t = t

    valid = [(h, path) | a@(h, path, _) <- named, problemOf a == Nothing]
    problems =
        [p | Just p <- map problemOf named]
            ++ [showPath path <> " has an x-mcp-header that is not a string" | path <- notString]
            ++ [ "x-mcp-header at " <> showPath path
                    <> " is not reachable from the root through properties alone"
               | path <- unreachable
               ]

    showPath = T.intercalate "."
    tchar c = isAsciiAlphaNum c || c `elem` ("!#$%&'*+-.^_`|~" :: String)
    isAsciiAlphaNum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

-- | The keywords whose values are subschemas (other than @properties@).
subschemaKeys :: [Text]
subschemaKeys =
    [ "items"
    , "prefixItems"
    , "additionalItems"
    , "unevaluatedItems"
    , "contains"
    , "additionalProperties"
    , "unevaluatedProperties"
    , "patternProperties"
    , "propertyNames"
    , "dependentSchemas"
    , "allOf"
    , "anyOf"
    , "oneOf"
    , "not"
    , "if"
    , "then"
    , "else"
    , "$defs"
    , "definitions"
    ]

{- | The problems of the @x-mcp-header@ annotations in a tool's input schema
(see 'headerAnnotationProblems'); empty when all are valid.
-}
schemaHeaderAnnotationProblems :: InputSchema -> [Text]
schemaHeaderAnnotationProblems = snd . headerAnnotations

{- | The problems of the @x-mcp-header@ annotations of a tool list, each
prefixed with the tool's name; empty when every annotation is valid.  An
application can assert that it is empty (e.g. in a test) for the tools it
publishes.  An annotation is invalid when its value is not an HTTP
field-name token, when it is on a parameter whose type is not @integer@,
@string@ or @boolean@, when it is not reachable from the schema root
through @properties@ keys alone, or when it differs from another
annotation of the same schema only in letter case.

A client must reject a tool with an invalid annotation, so
'withToolHandlers' publishes the tool without its invalid annotations
('sanitizeHeaderAnnotations') and checks headers only for the valid ones;
the tool stays callable.
-}
headerAnnotationProblems :: [Tool] -> [Text]
headerAnnotationProblems tools =
    [ t_name <> ": " <> p
    | Tool{name = t_name, inputSchema = schema} <- tools
    , p <- schemaHeaderAnnotationProblems schema
    ]

{- | The input schema without its invalid @x-mcp-header@ annotations (see
'headerAnnotationProblems'); valid annotations and everything else are
kept.
-}
sanitizeHeaderAnnotations :: InputSchema -> InputSchema
sanitizeHeaderAnnotations schema@InputSchema{properties = props}
    | null (schemaHeaderAnnotationProblems schema) = schema
    | otherwise = schema{properties = Map.mapWithKey (\k v -> property [k] v) <$> props}
  where
    keep = fst (headerAnnotations schema)
    property :: [Text] -> Value -> Value
    property path (Aeson.Object o) =
        let without_invalid
                | any (\(_, p) -> p == path) keep = o
                | otherwise = KM.delete "x-mcp-header" o
         in Aeson.Object $
                KM.mapWithKey
                    ( \k v -> case Key.toText k of
                        "properties"
                            | Aeson.Object sub <- v ->
                                Aeson.Object (KM.mapWithKey (child path) sub)
                        kt | kt `elem` subschemaKeys -> stripAll v
                        _ -> v
                    )
                    without_invalid
    property _ v = v
    child path k = property (path ++ [Key.toText k])
    -- Below subschema keywords no annotation is reachable: remove them all.
    stripAll = \case
        Aeson.Object o -> Aeson.Object (KM.map stripAll (KM.delete "x-mcp-header" o))
        Aeson.Array a -> Aeson.Array (fmap stripAll a)
        v -> v

{- | Type family used to configure the handler state threaded through 'MCPServerT'.
Users must provide a type instance before using the MCP server, e.g.
@type instance MCPHandlerState = MyState@.
-}
type family MCPHandlerState

{- | Type family used to configure the user type for authentication.
Users must provide a type instance before using the MCP server, e.g.
@type instance MCPHandlerUser = MyUser@.
-}
type family MCPHandlerUser

{- | Type family for the list of @servant-auth@ schemes accepted by the
authenticated HTTP transport, t'MCP.Server.HTTP.MCPAPI'.

Applications that serve t'MCP.Server.HTTP.MCPAPI' must provide exactly one type
instance, otherwise @serveWithContext@ fails with a missing @AreAuths MCPAuth ...@
instance.  To authenticate with JWT bearer tokens, as earlier versions of this
library did unconditionally (needs @DataKinds@ and @TypeFamilies@):

@
import Servant.Auth.Server (JWT)

type instance MCPAuth = '[JWT]
@

Whatever this instance lists, @servant-auth-server@'s @Auth@ combinator
always requires a @CookieSettings@ and a @JWTSettings@ in the Servant context
and a @ToJWT@ instance for 'MCPHandlerUser': it uses them to attach a signed
session cookie to authenticated responses.  For @'[JWT]@ the user type also
needs @FromJWT@.

Any other scheme with a @servant-auth-server@ @IsAuth@ instance can be listed
instead, e.g. a custom opaque-token scheme.  It adds the entries of its
@AuthArgs@ to the context; the two settings and the @ToJWT@ instance are
still required.  Without a JWT scheme the instance can be a dummy such as
@encodeJWT _ = emptyClaimsSet@ (@Crypto.JWT@ from @jose@), and the @JWTSettings@ can
use a freshly generated key.  The stdio transport and
'MCP.Server.HTTP.simpleHttpApp' do not use this type family and need no
instance.
-}
type family MCPAuth :: [Type]

{- | MCP server state maintained across requests.

Contains all information needed to process MCP requests including
initialization status, handler state, and capability declarations.
-}
data MCPServerState = MCPServerState
    { mcp_server_initialized :: Bool
    -- ^ Whether @initialize@ has been called.  Gates requests on the stdio
    -- transport; on the HTTP transports it only decides when
    -- 'mcp_handler_init' runs (see 'processMethod').
    , mcp_handler_state :: MCPHandlerState
    -- ^ Current handler state for this session
    , mcp_current_user :: Maybe MCPHandlerUser
    -- ^ Authenticated user for the request currently being processed.  Set
    -- per request by the authenticated HTTP transport before each handler runs and
    -- cleared afterward; always 'Nothing' under stdio and 'MCP.Server.HTTP.simpleHttpApp'.
    -- Prefer reading this via 'getCurrentUser' rather than touching the
    -- field directly.
    , mcp_handler_init :: Maybe (MCPHandlerUser -> MCPHandlerState -> IO MCPHandlerState)
    -- ^ Initialize the handler state on server initialization
    , mcp_handler_finalize :: Maybe (MCPHandlerState -> IO MCPHandlerState)
    -- ^ Finalize the handler state after each request
    , mcp_client_capabilities :: Maybe ClientCapabilities
    -- ^ Client's declared capabilities, as sent with the last @initialize@.
    -- Process-wide: on the HTTP transports, which have no sessions, it holds
    -- whichever client initialized last; use 'getRequestContext' instead.
    , mcp_request_context :: Maybe RequestContext
    -- ^ Context of the request currently being processed.  Set per request
    -- by every transport before each handler runs and cleared afterward.
    -- Prefer reading this via 'getRequestContext'.
    , mcp_log_level :: Maybe LoggingLevel
    -- ^ Log level
    , mcp_pending_responses :: IntMap (MVar (Either JSONRPCErrorInfo Aeson.Value))
    -- ^ Server-to-client requests (see 'ProcessClientInput') waiting for the
    -- client's answer on the HTTP transports, by request id: 'Right' with the
    -- client's result, or 'Left' with the error the client answered with
    , mcp_server_capabilities :: ServerCapabilities
    -- ^ Server's declared capabilities
    , mcp_implementation :: Implementation
    -- ^ Server implementation metadata
    , mcp_instructions :: Maybe Text
    -- ^ Optional instructions for clients
    , mcp_process_handlers :: ProcessHandlers
    -- ^ Handlers for MCP methods
    , mcp_origin_policy :: OriginPolicy
    -- ^ Which browser origins the HTTP transports serve: the MCP
    -- specification requires servers to validate the @Origin@ header of
    -- every request against DNS rebinding attacks and to answer an invalid
    -- one with @403 Forbidden@.  A request without an @Origin@ header
    -- (non-browser clients) is never affected.  'initMCPServerState' sets
    -- 'OriginRejectAll'.  On the authenticated transport authentication is
    -- checked first.  The stdio transport ignores this field.
    , mcp_cache_policy :: Text -> CachePolicy
    -- ^ The caching hints (@ttlMs@, @cacheScope@) of the results revision
    -- @2026-07-28@ calls cacheable, by method: @server\/discover@,
    -- @tools\/list@, @prompts\/list@, @resources\/list@,
    -- @resources\/templates\/list@ and @resources\/read@ (it is asked
    -- only for those).  For example, lists the same for every user and
    -- reads that depend on the caller:
    --
    -- @
    -- mcp_cache_policy = \\m -> if m == \"resources\/read\"
    --     then CachePolicy 60000 CachePrivate
    --     else CachePolicy 300000 CachePublic
    -- @
    --
    -- 'initMCPServerState' sets @const 'defaultCachePolicy'@.  The typed
    -- results of the built-in handlers (e.g. t'ListToolsResult') have no
    -- @ttlMs@ or @cacheScope@ field, so this policy is how they get their
    -- hints; only a raw result of the 'fallbackHandler' can carry hints of
    -- its own, which are then kept.  Legacy-era results never carry them.
    , mcp_error_data :: Maybe (Int, Text, Aeson.Value)
    -- ^ The @data@ member set by 'rpcErrorWithData' (and the helpers built
    -- on it), together with the code and message of the error it belongs
    -- to.  The transports read and clear it after each handler call
    -- ('takeErrorData') and attach it only when the request ends with
    -- exactly that error, so it never outlives the request and never
    -- lands on a different error.
    , mcp_listen_max_lifetime_ms :: Maybe Int
    -- ^ How long, in milliseconds, an accepted @subscriptions\/listen@
    -- stream (revision @2026-07-28@, HTTP) stays open at most before the
    -- server ends it gracefully (the JSON-RPC response to the listen
    -- request, after which a client may listen again); 'Nothing' for no
    -- limit.  'initMCPServerState' sets 30 minutes: clients reopen a
    -- stream the server closes, and some limit how often they do (Claude
    -- Code documents waiting about six hours after five reopens within an
    -- hour of streams that stayed open longer than ten seconds), so the
    -- default stays at two server-side closures an hour, leaving room for
    -- network drops.  Each open stream holds
    -- one connection and one thread; the library sends no change
    -- notifications on it yet, only keep-alive comments every 15 seconds.
    -- The stdio transport sends the acknowledgement only and ignores this.
    -- Any value is safe, up to @Just maxBound@ (in effect no limit); a
    -- negative one closes the stream right after the acknowledgement.
    }

{- | Normalize @_meta@ fields in JSON-RPC responses.
Promotes the contents of @_meta@ objects up one level and removes the @_meta@ key.

The transports apply it to every result of a legacy-era request, so the
members of a @_meta@ (of the result, a tool, a content block, ...) reach a
legacy client as members of the enclosing object; the original library did
this from its first version, and the legacy output is kept byte for byte.
Results of modern-era requests are not flattened: they carry @_meta@ as
@_meta@ (see "MCP.Server.Modern").
-}

recurReplaceMeta :: Aeson.Value -> Aeson.Value
recurReplaceMeta (Aeson.Array arr) =
    Aeson.Array $ fmap recurReplaceMeta arr
recurReplaceMeta o@(Aeson.Object _)
    | Aeson.Object obj' <- replaceMeta o =
        Aeson.Object $ fmap recurReplaceMeta obj'
recurReplaceMeta v = v

{- | A JSON-RPC result must be an object: the transports send a legacy
handler's @null@ result as @{}@ (some clients, e.g. those built on the
TypeScript SDK, drop a response whose result is @null@).  Every other
value goes through 'recurReplaceMeta', as legacy results always have.
-}
legacyResultValue :: Aeson.Value -> Aeson.Value
legacyResultValue Aeson.Null = object []
legacyResultValue v = recurReplaceMeta v

-- | Replace @_meta@ at the top level of an object
replaceMeta :: Aeson.Value -> Aeson.Value
replaceMeta (Aeson.Object obj)
    | Just (Aeson.Object meta) <- KM.lookup "_meta" obj =
        Aeson.Object $ KM.delete "_meta" obj `KM.union` meta
replaceMeta v = v

{- | The error a request ends with when the client answers the request's
server-to-client request ('ProcessClientInput') with a JSON-RPC error, for
example because the user declined a sampling request.

The code is @-32603@ ('iNTERNAL_ERROR'): the server could not complete the
request.  The message names the server-to-client method and carries the
client's message; @data@ holds the client's error object unchanged.  Both
the HTTP and the stdio transport answer this way.
-}
clientInputErrorInfo ::
    -- | Method of the server-to-client request, e.g. @sampling\/createMessage@
    Text ->
    -- | The error the client answered with
    JSONRPCErrorInfo ->
    JSONRPCErrorInfo
clientInputErrorInfo ci_mthd client_err@(JSONRPCErrorInfo _ client_msg _) =
    JSONRPCErrorInfo
        iNTERNAL_ERROR
        ("Client answered " <> ci_mthd <> " with an error: " <> client_msg)
        (Just (toJSON client_err))

{- | Answer the current request with a JSON-RPC error that carries a @data@
member.  'ProcessRPCError' has no room for @data@, so this stores it in
'mcp_error_data', where the transports pick it up when they send the error;
handlers return the result as usual:

@
handler params = rpcErrorWithData iNVALID_PARAMS \"Unknown region\" (object [\"region\" .= r])
@

The data is bound to this code and message and to the current request: it
is attached only when this same request ends with a 'ProcessRPCError' with
the same code and message, and it is cleared when the request ends, so it
never reaches another request.  Within the request the binding is by code
and message only: a different error (e.g. a handler that inspects the
result and returns another error) gets no @data@, but an error that happens
to have the same code and message does (e.g. a declining 'fallbackHandler'
that stored data under @-32601@ \"Method not found\", the library's own
answer).  The last call wins.
-}
rpcErrorWithData :: Int -> Text -> Aeson.Value -> MCPServerT (ProcessResult a)
rpcErrorWithData code msg err_data = do
    modify $ \st -> st{mcp_error_data = Just (code, msg, err_data)}
    return (ProcessRPCError code msg)

{- | Read and clear 'mcp_error_data', and return its @data@ if the given
result is the error it was set for (same code and message), 'Nothing'
otherwise.  The transports call it after every handler call; applications
that call 'processMethod' directly can use it to see the @data@ of a
'ProcessRPCError'.
-}
takeErrorData :: ProcessResult a -> StateT MCPServerState IO (Maybe Aeson.Value)
takeErrorData res = do
    stored <- gets mcp_error_data
    modify $ \st -> st{mcp_error_data = Nothing}
    return $ case (res, stored) of
        (ProcessRPCError code msg, Just (code', msg', err_data))
            | code == code' && msg == msg' -> Just err_data
        _ -> Nothing

{- | Run one step of a request on the server state with 'mcp_error_data'
cleared before and after, whatever the step's outcome: a result, a
JSON-RPC error, a 'Left' from a continuation or a server error.  The
transports run every handler call (the request's own and each
'ProcessClientInput' continuation) through it, so data set by one request
can never be attached to another, even when the step ends without
'takeErrorData' matching it.  (If the step throws an exception, its state
is discarded and the caller's, in which the field is clear, stays.)
-}
withClearedErrorData :: StateT MCPServerState IO a -> StateT MCPServerState IO a
withClearedErrorData action = do
    modify $ \st -> st{mcp_error_data = Nothing}
    res <- action
    modify $ \st -> st{mcp_error_data = Nothing}
    return res

{- | Answer a @resources\/read@ (or another request about a resource) for a
URI that names no resource, with the error code of the request's era and
@data: {\"uri\": ...}@:

* 'ModernEra': @-32602@ (invalid params), as revision @2026-07-28@ requires
  (it forbids the former @-32002@).
* 'LegacyEra' or no request context: @-32002@ ('rESOURCE_NOT_FOUND'), the
  code of revision @2025-06-18@.
-}
resourceNotFound :: Text -> MCPServerT (ProcessResult a)
resourceNotFound res_uri = do
    era <- maybe LegacyEra request_era <$> getRequestContext
    let code = case era of
            ModernEra -> iNVALID_PARAMS
            LegacyEra -> rESOURCE_NOT_FOUND
    rpcErrorWithData code "Resource not found" (object ["uri" Aeson..= res_uri])

{- | The part of the given client capabilities that the client of the
current request did not declare, or 'Nothing' when it declared all of them.

The required capabilities are written as a @ClientCapabilities@ JSON
object, e.g. @{\"sampling\": {}}@, @{\"elicitation\": {\"url\": {}}}@ or
@{\"extensions\": {\"io.modelcontextprotocol\/skills\": {}}}@.  A member
counts as declared when the client's capabilities have the same key; for
an object value the check continues with its members, so
@{\"elicitation\": {}}@ needs only @elicitation@ while
@{\"elicitation\": {\"url\": {}}}@ needs @elicitation.url@.

The client's capabilities are 'request_client_capabilities_raw' of the
request context.  When they are not known (a legacy request on HTTP, which
has no sessions, or no request context at all), nothing is reported
missing: the server cannot tell.
-}
missingClientCapabilities :: Aeson.Value -> MCPServerT (Maybe Aeson.Value)
missingClientCapabilities required = do
    declared <- (>>= request_client_capabilities_raw) <$> getRequestContext
    return $ case declared of
        Nothing -> Nothing
        Just decl -> missingFrom required decl
  where
    missingFrom (Aeson.Object req) (Aeson.Object decl) =
        let missing =
                KM.mapMaybeWithKey (\k v -> maybe (Just v) (missingFrom v) (KM.lookup k decl)) req
         in if KM.null missing then Nothing else Just (Aeson.Object missing)
    missingFrom (Aeson.Object req) _
        | KM.null req = Nothing
        | otherwise = Just (Aeson.Object req)
    missingFrom _ _ = Nothing

{- | Run a handler only when the client of the current request declared the
given capabilities (see 'missingClientCapabilities' for how they are
written and compared); otherwise answer with JSON-RPC error @-32021@
('mISSING_REQUIRED_CLIENT_CAPABILITY'), whose @data.requiredCapabilities@
names the missing ones, as revision @2026-07-28@ requires.  On HTTP that
error is sent with status @400@.  A legacy request (whose capabilities are
known only on stdio, from @initialize@) gets the same @data@ with code
@-32602@ (invalid params) instead, as @-32021@ does not exist in revision
@2025-06-18@.

@
callToolHandler = Just $ \\params ->
    requireClientCapabilities (object [\"sampling\" .= object []]) (summarise params)
@

When the client's capabilities are not known the handler runs.
-}
requireClientCapabilities ::
    Aeson.Value -> MCPServerT (ProcessResult a) -> MCPServerT (ProcessResult a)
requireClientCapabilities required action = do
    missing <- missingClientCapabilities required
    case missing of
        Nothing -> action
        Just caps -> do
            era <- maybe LegacyEra request_era <$> getRequestContext
            let code = case era of
                    ModernEra -> mISSING_REQUIRED_CLIENT_CAPABILITY
                    LegacyEra -> iNVALID_PARAMS
            rpcErrorWithData
                code
                "Missing required client capability"
                (object ["requiredCapabilities" Aeson..= caps])

{- | Draw the id of a new server-to-client request ('ProcessClientInput').

The id is read from the operating system's cryptographically secure random
source (@getEntropy@ from the @entropy@ package) and is uniform on
@[0, 2^53)@, so every JSON client
(JavaScript included) represents it exactly.  An id that is already a key of
the given map of pending requests is drawn again.  The id is the capability
that lets a client answer the request on the HTTP transports; see
'ProcessClientInput'.
-}
newServerRequestId :: IntMap a -> IO Int
newServerRequestId pending = do
    bytes <- getEntropy 8
    let word = BS.foldl' (\acc b -> acc `shiftL` 8 .|. fromIntegral b) (0 :: Word64) bytes
        -- Ints are 64 bits wide on every platform GHC supports for this
        -- library, so the masked value fits.
        r_id = fromIntegral (word .&. (fromIntegral serverRequestIdBound - 1))
    if IM.member r_id pending
        then newServerRequestId pending
        else return r_id

-- | Exclusive upper bound of the ids 'newServerRequestId' draws: @2^53@.
serverRequestIdBound :: Integer
serverRequestIdBound = 2 ^ (53 :: Int)

-- | Check if a RequestId is valid according to JSON-RPC 2.0 spec.
isValidRequestId :: RequestId -> Bool
isValidRequestId (RequestId v) =
    case v of
        Aeson.Number _ -> True
        Aeson.String _ -> True
        Aeson.Null -> True
        _ -> False

-- | Methods that can be called without initialization
allowedWithoutInitialization :: Set Text
allowedWithoutInitialization = Set.fromList ["ping", "initialize"]

-- | Methods that are allowed without parameters (null params -> empty object)
allowedWithoutParams :: Set Text
allowedWithoutParams =
    Set.fromList
        [ "resources/list"
        , "resources/templates/list"
        , "tools/list"
        , "prompts/list"
        ]

{- | Route an incoming JSON-RPC method to the appropriate handler.

This is the transport-agnostic core of the MCP server, used by both
the HTTP and stdio transports.  It parses method parameters before
delegating to the t'ProcessHandlers'.  A method that has no handler there
goes to the 'fallbackHandler', if one is set, with its raw params.

Modern-era requests (revision @2026-07-28@) do not come here directly: the
transports send them through @runModernRequest@ in "MCP.Server.Modern",
which answers @server\/discover@ and @subscriptions\/listen@ and rejects
the removed methods before it calls this function with 'True'.

The 'Bool' says whether the client sending this request has initialized
the connection.  When it is 'False', only @\"ping\"@ and @\"initialize\"@
are accepted and every other method is answered with @-32002@
('sERVER_NOT_INITIALIZED').  How the transports pass it:

* __stdio__ ('MCP.Server.Stdio.serveStdio'): one process serves one client,
  so it passes 'mcp_server_initialized', which @initialize@ sets.  The
  lifecycle gate applies.
* __HTTP__ (both transports in "MCP.Server.HTTP"): always 'True'.  There are
  no sessions, so the process-wide flag would let one client's
  @initialize@ open the server for every other client, and after a restart
  turn away every connected client until some client initializes again.
  This is a protocol-lifecycle check, not access control: authentication
  on the authenticated transport is checked on every request regardless.

Applications that call 'processMethod' directly (for example in tests)
choose the gate the same way.
-}
processMethod :: Bool -> Text -> Aeson.Value -> StateT MCPServerState IO (ProcessResult Aeson.Value)
processMethod False mthd _ | not $ mthd `Set.member` allowedWithoutInitialization = server_not_initialized
processMethod _ mthd params = do
    handlers <- gets mcp_process_handlers
    case fallbackHandler handlers of
        Just fallback | not (hasOwnHandler handlers mthd) -> do
            res <- runExceptT (fallback mthd params)
            case res of
                Left err -> return $ ProcessServerError err
                Right (Just result) -> return result
                Right Nothing -> processKnownMethod mthd params
        _ -> processKnownMethod mthd params

{- | Whether the library answers a method with a handler of its own: the
lifecycle methods it always answers, and the built-in methods whose handler
in t'ProcessHandlers' is set.  Derived from 'builtinMethod', like the
routing itself.
-}
hasOwnHandler :: ProcessHandlers -> Text -> Bool
hasOwnHandler handlers mthd = maybe False (`builtin_handled` handlers) (builtinMethod mthd)

-- | The library's own routing, after the initialization gate.
processKnownMethod :: Text -> Aeson.Value -> StateT MCPServerState IO (ProcessResult Aeson.Value)
processKnownMethod mthd params =
    case builtinMethod mthd of
        Nothing -> method_not_found
        Just builtin -> builtin_run builtin params'
  where
    params'
        | Aeson.Null <- params, mthd `Set.member` allowedWithoutParams = object []
        | otherwise = params

-- | A method the library routes itself.
data BuiltinMethod = BuiltinMethod
    { builtin_handled :: ProcessHandlers -> Bool
    -- ^ Whether the library has a handler for it with these handlers
    , builtin_run :: Aeson.Value -> StateT MCPServerState IO (ProcessResult Aeson.Value)
    -- ^ Answer it, given its params
    }

{- | The one table of built-in methods: both 'processKnownMethod' and
'hasOwnHandler' (which decides when the 'fallbackHandler' is consulted)
read it, so a method added here is routed and shadows the fallback at once.
-}
builtinMethod :: Text -> Maybe BuiltinMethod
builtinMethod = \case
    "resources/list" -> viaHandler listResourcesHandler
    "resources/read" -> viaHandler readResourceHandler
    "resources/subscribe" -> viaHandler subscribeHandler
    "resources/unsubscribe" -> viaHandler unsubscribeHandler
    "tools/list" -> viaHandler listToolsHandler
    "tools/call" -> viaHandler callToolHandler
    "prompts/list" -> viaHandler listPromptsHandler
    "prompts/get" -> viaHandler getPromptHandler
    "resources/templates/list" -> viaHandler listResourceTemplatesHandler
    "completion/complete" -> viaHandler completeHandler
    "ping" -> always $ \_ -> return $ ProcessSuccess (toJSON $ object [])
    "logging/setLevel" -> always setLogLevel
    "initialize" -> always initialize
    _ -> Nothing
  where
    viaHandler ::
        (Aeson.FromJSON a, Aeson.ToJSON b) =>
        (ProcessHandlers -> Maybe (a -> MCPServerT (ProcessResult b))) ->
        Maybe BuiltinMethod
    viaHandler handler = Just $ BuiltinMethod (isJust . handler) (runProcessHandler handler)
    always = Just . BuiltinMethod (const True)

    setLogLevel p = case fromJSON @SetLevelParams p of
        Aeson.Error e -> invalid_params e
        Aeson.Success (SetLevelParams{level = level}) -> do
            modify $ \s -> s{mcp_log_level = Just level}
            return $ ProcessSuccess (object [])

    initialize p = case fromJSON @InitializeParams p of
        Aeson.Error e -> invalid_params e
        Aeson.Success (InitializeParams{capabilities = capabilities}) -> do
            MCPServerState{..} <- get
            modify $ \s ->
                s
                    { mcp_server_initialized = True
                    , mcp_client_capabilities = Just capabilities
                    }
            let result =
                    InitializeResult
                        { protocolVersion = pROTOCOL_VERSION
                        , capabilities = mcp_server_capabilities
                        , serverInfo = mcp_implementation
                        , instructions = mcp_instructions
                        , _meta = Nothing
                        }
            return $ ProcessSuccess $ toJSON result

-- | Standard JSON-RPC error responses
missing_params :: StateT MCPServerState IO (ProcessResult Aeson.Value)
missing_params = return $ ProcessRPCError iNVALID_PARAMS "Missing params"

invalid_params :: String -> StateT MCPServerState IO (ProcessResult Aeson.Value)
invalid_params = return . ProcessRPCError iNVALID_PARAMS . ("Invalid params: " <>) . T.pack

server_not_initialized :: StateT MCPServerState IO (ProcessResult Aeson.Value)
server_not_initialized = return $ ProcessRPCError sERVER_NOT_INITIALIZED "Server not initialized"

method_not_found :: StateT MCPServerState IO (ProcessResult Aeson.Value)
method_not_found = return $ ProcessRPCError mETHOD_NOT_FOUND "Method not found"

-- | Helper to run a process handler with argument parsing
runProcessHandler ::
    forall a b.
    (Aeson.FromJSON a, Aeson.ToJSON b) =>
    (ProcessHandlers -> Maybe (a -> MCPServerT (ProcessResult b))) ->
    Aeson.Value ->
    StateT MCPServerState IO (ProcessResult Aeson.Value)
runProcessHandler _ Aeson.Null = missing_params
runProcessHandler handler arg_value =
    case fromJSON @a arg_value of
        Aeson.Error err -> invalid_params err
        Aeson.Success arg -> do
            handlerImpl <- gets (handler . mcp_process_handlers)
            case handlerImpl of
                Just impl -> do
                    impl_res <- runExceptT $ impl arg
                    case impl_res of
                        Left err -> return $ ProcessServerError err
                        Right res -> return $ fmap toJSON res
                Nothing -> method_not_found
