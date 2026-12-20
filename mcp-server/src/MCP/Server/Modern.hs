{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- |
Module:      MCP.Server.Modern
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

The stateless protocol revision @2026-07-28@ (the 'ModernEra'), as far as
it does not depend on the transport.  Both transports serve it next to the
session-based revision @2025-06-18@ (the 'LegacyEra') and use this module
for the parts they share; HTTP adds the header checks of the Streamable
HTTP transport (see "MCP.Server.HTTP.Internal").

__This is an internal interface and may change in any release without
notice.__  Applications use "MCP.Server" (which does not re-export this
module); serving the new revision needs nothing from here.  It is exposed
for tests and for transports built outside the library.

= Telling the eras apart

'requestEra' classifies each JSON-RPC request by its body alone: a request
whose @params._meta@ has @io.modelcontextprotocol\/protocolVersion@, or
whose method is @server\/discover@, is modern; every other request is
legacy, which keeps every existing client (they send @initialize@ and no
such member) on the old code path.  The HTTP transport also treats a
request as modern when its @MCP-Protocol-Version@ header names a modern
revision, so that a modern request without @_meta@ is told what is wrong
with it instead of being taken for a legacy one.

= What a modern request sees

* Nothing another request left behind: the initialization flag, the client
  capabilities and protocol version stored by a legacy @initialize@, and the
  @mcp_handler_init@ hook are neither read nor changed, and the log level
  set with @logging\/setLevel@ is not changed and does not affect the
  protocol.  (The HTTP transport's own debug output on stdout still follows
  the process-wide 'mcp_log_level', for both eras.)  The request context
  ('getRequestContext') is built from the request's own @_meta@
  ('modernRequestContext').  The handler state ('mcp_handler_state') is
  shared by every request, as before; @mcp_handler_finalize@ runs after
  every request that reached the handlers (one rejected while its @_meta@
  or headers are validated does not run it), on HTTP and stdio alike.
* @initialize@, @ping@, @logging\/setLevel@, @resources\/subscribe@ and
  @resources\/unsubscribe@ do not exist ('removedInModernEra'): @-32601@.
* @server\/discover@ is answered by the library ('discoverResult').
* @subscriptions\/listen@ is answered by the library: @-32601@ when the
  server advertises nothing a client could subscribe to, otherwise an
  acknowledgement that promises no notification types (the library has no
  way to send change notifications), see 'ModernOutcome'.
* Every result carries @resultType: \"complete\"@, the cacheable ones
  @ttlMs@ and @cacheScope@ (from 'mcp_cache_policy'), and
  @_meta[\"io.modelcontextprotocol\/serverInfo\"]@, each unless the result
  already has it (only a raw result of the 'fallbackHandler' can carry the
  first three); @_meta@ objects are sent as @_meta@ ('modernResultValue').
* Error codes the revision forbids are not sent ('modernErrorInfo').
* A handler that asks the client for input ('ProcessClientInput') gets an
  error instead of a server-to-client request: this revision has no such
  requests, and its replacement, multi round-trip requests
  (@InputRequiredResult@), is not supported yet.
-}
module MCP.Server.Modern (
    -- * Era classification
    requestEra,
    isModernProtocolVersion,

    -- * Per-request metadata
    RequestMeta (..),
    requestMetaVersion,
    parseRequestMeta,
    modernRequestContext,
    unsupportedVersionError,

    -- * Processing
    ModernOutcome (..),
    runModernRequest,
    removedInModernEra,
    cacheableMethods,
    hasSubscribableCapability,
    discoverResult,
    subscriptionAcknowledgement,
    subscriptionClosure,

    -- * Results and errors
    modernResultValue,
    modernErrorInfo,
    clientInputUnsupported,
) where

import Control.Monad.Except (runExceptT)
import Control.Monad.State.Lazy
import Data.Aeson (object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import MCP.Server.Common
import Network.HTTP.Types (RequestHeaders)

-- ---------------------------------------------------------------------------
-- Era classification
-- ---------------------------------------------------------------------------

{- | The era of a JSON-RPC request (or notification), from its method and
params: 'ModernEra' when @params._meta@ has the key
@io.modelcontextprotocol\/protocolVersion@ (whatever its value) or the
method is @server\/discover@, otherwise 'LegacyEra'.
-}
requestEra :: Text -> Aeson.Value -> ProtocolEra
requestEra mthd params
    | mthd == "server/discover" = ModernEra
    | isJust (requestMetaObject params >>= KM.lookup (Key.fromText mETA_PROTOCOL_VERSION)) =
        ModernEra
    | otherwise = LegacyEra

-- | Whether a protocol version is one of 'sUPPORTED_MODERN_PROTOCOL_VERSIONS'.
isModernProtocolVersion :: Text -> Bool
isModernProtocolVersion = (`elem` sUPPORTED_MODERN_PROTOCOL_VERSIONS)

-- | The @_meta@ object of a request's params, if there is one.
requestMetaObject :: Aeson.Value -> Maybe Aeson.Object
requestMetaObject (Aeson.Object params) = case KM.lookup "_meta" params of
    Just (Aeson.Object meta) -> Just meta
    _ -> Nothing
requestMetaObject _ = Nothing

-- ---------------------------------------------------------------------------
-- Per-request metadata
-- ---------------------------------------------------------------------------

-- | The protocol members of a modern request's @_meta@.
data RequestMeta = RequestMeta
    { meta_protocol_version :: Text
    -- ^ @io.modelcontextprotocol\/protocolVersion@ (required)
    , meta_client_capabilities_raw :: Aeson.Value
    -- ^ @io.modelcontextprotocol\/clientCapabilities@ as sent (required, an object)
    , meta_client_capabilities :: Maybe ClientCapabilities
    -- ^ The same, decoded, when it decodes as t'ClientCapabilities'
    , meta_log_level :: Maybe LoggingLevel
    -- ^ @io.modelcontextprotocol\/logLevel@ (optional)
    }
    deriving (Show, Eq)

{- | The protocol version a modern request names in
@_meta[\"io.modelcontextprotocol\/protocolVersion\"]@.  It is read before
anything else, because the header checks compare with it and an unsupported
version must be answered with @-32022@ whatever the rest of @_meta@ looks
like.  'Left' when params, @_meta@ or the member are missing or not of the
right type (answered with @-32602@).
-}
requestMetaVersion :: Aeson.Value -> Either Text Text
requestMetaVersion params = do
    meta <- case params of
        Aeson.Object o -> case KM.lookup "_meta" o of
            Just (Aeson.Object m) -> Right m
            Just _ -> Left "params._meta must be an object"
            Nothing -> Left "Missing params._meta"
        Aeson.Null -> Left "Missing params._meta"
        _ -> Left "params must be an object"
    case KM.lookup (Key.fromText mETA_PROTOCOL_VERSION) meta of
        Just (Aeson.String v) -> Right v
        Just _ -> Left ("_meta." <> mETA_PROTOCOL_VERSION <> " must be a string")
        Nothing -> Left ("Missing _meta." <> mETA_PROTOCOL_VERSION)

{- | Read the protocol members of a modern request's @_meta@ from its params.
'Left' says what is missing or malformed; such a request is answered with
@-32602@ (invalid params), on HTTP with status @400@.

Required: @params@ is an object with a @_meta@ object holding
@io.modelcontextprotocol\/protocolVersion@ (a string) and
@io.modelcontextprotocol\/clientCapabilities@ (an object).  Optional:
@io.modelcontextprotocol\/logLevel@, which must be a logging level when
present.  @io.modelcontextprotocol\/clientInfo@ is not required and not
checked.
-}
parseRequestMeta :: Aeson.Value -> Either Text RequestMeta
parseRequestMeta params = do
    meta <- case params of
        Aeson.Object o -> case KM.lookup "_meta" o of
            Just (Aeson.Object m) -> Right m
            Just _ -> Left "params._meta must be an object"
            Nothing -> Left "Missing params._meta"
        Aeson.Null -> Left "Missing params._meta"
        _ -> Left "params must be an object"
    version <- case KM.lookup (Key.fromText mETA_PROTOCOL_VERSION) meta of
        Just (Aeson.String v) -> Right v
        Just _ -> Left ("_meta." <> mETA_PROTOCOL_VERSION <> " must be a string")
        Nothing -> Left ("Missing _meta." <> mETA_PROTOCOL_VERSION)
    caps <- case KM.lookup (Key.fromText mETA_CLIENT_CAPABILITIES) meta of
        Just c@(Aeson.Object _) -> Right c
        Just _ -> Left ("_meta." <> mETA_CLIENT_CAPABILITIES <> " must be an object")
        Nothing -> Left ("Missing _meta." <> mETA_CLIENT_CAPABILITIES)
    level <- case KM.lookup (Key.fromText mETA_LOG_LEVEL) meta of
        Nothing -> Right Nothing
        Just v -> case Aeson.fromJSON v of
            Aeson.Success l -> Right (Just l)
            Aeson.Error _ -> Left ("_meta." <> mETA_LOG_LEVEL <> " is not a logging level")
    return
        RequestMeta
            { meta_protocol_version = version
            , meta_client_capabilities_raw = caps
            , meta_client_capabilities = case Aeson.fromJSON caps of
                Aeson.Success c -> Just c
                Aeson.Error _ -> Nothing
            , meta_log_level = level
            }

{- | The t'RequestContext' of a modern request: 'ModernEra', and the protocol
version, client capabilities and log level of its @_meta@, plus the HTTP
headers when there are any.
-}
modernRequestContext :: RequestMeta -> Maybe RequestHeaders -> RequestContext
modernRequestContext RequestMeta{..} hdrs =
    RequestContext
        { request_era = ModernEra
        , request_protocol_version = Just meta_protocol_version
        , request_client_capabilities = meta_client_capabilities
        , request_client_capabilities_raw = Just meta_client_capabilities_raw
        , request_log_level = meta_log_level
        , request_http_headers = hdrs
        }

{- | @-32022@ ('uNSUPPORTED_PROTOCOL_VERSION') with
@data: {supported, requested}@ when the request names a version that is not
in 'sUPPORTED_MODERN_PROTOCOL_VERSIONS', otherwise 'Nothing'.  @supported@ is
'sUPPORTED_PROTOCOL_VERSIONS', as in @server\/discover@.  On HTTP it is
sent with status @400@.

When the requested version is one the server supports only through
@initialize@ (a session-based revision, 'sUPPORTED_LEGACY_PROTOCOL_VERSIONS'),
@supported@ lists it too, which taken literally would invite the client to
retry with the same version.  The message then says so, and @data@ gets a
further member, @initializeOnly@, naming those revisions: a client wanting
one of them sends @initialize@ (without @_meta@); in @_meta@ it names a
version of @supported@ that is not in @initializeOnly@.
-}
unsupportedVersionError :: Text -> Maybe JSONRPCErrorInfo
unsupportedVersionError v
    | isModernProtocolVersion v = Nothing
    | v `elem` sUPPORTED_LEGACY_PROTOCOL_VERSIONS =
        Just $
            JSONRPCErrorInfo
                uNSUPPORTED_PROTOCOL_VERSION
                ( "Protocol version "
                    <> v
                    <> " is supported only through initialize, not in _meta; name one of "
                    <> T.intercalate ", " sUPPORTED_MODERN_PROTOCOL_VERSIONS
                    <> " in _meta, or send initialize without _meta"
                )
                ( Just $
                    object
                        [ "supported" .= sUPPORTED_PROTOCOL_VERSIONS
                        , "requested" .= v
                        , "initializeOnly" .= sUPPORTED_LEGACY_PROTOCOL_VERSIONS
                        ]
                )
    | otherwise =
        Just $
            JSONRPCErrorInfo
                uNSUPPORTED_PROTOCOL_VERSION
                "Unsupported protocol version"
                ( Just $
                    object
                        [ "supported" .= sUPPORTED_PROTOCOL_VERSIONS
                        , "requested" .= v
                        ]
                )

-- ---------------------------------------------------------------------------
-- Processing
-- ---------------------------------------------------------------------------

-- | How a modern request is answered.
data ModernOutcome
    = -- | With a single JSON-RPC response: a result or an error.
      ModernReply (Either JSONRPCErrorInfo Aeson.Value)
    | {- | @subscriptions\/listen@ was accepted: the transport sends
      'subscriptionAcknowledgement' and then keeps the subscription open
      (with no notifications to deliver) until the client ends it or, on
      HTTP, the given maximum lifetime in milliseconds
      ('mcp_listen_max_lifetime_ms', 'Nothing' for unlimited) has passed;
      the server then ends it gracefully with 'subscriptionClosure'.
      -}
      ModernListen (Maybe Int)

{- | Methods that revision @2026-07-28@ removed.  A modern request for one
of them is answered with @-32601@ (method not found) before any handler,
the 'fallbackHandler' included, is consulted.
-}
removedInModernEra :: Set Text
removedInModernEra =
    Set.fromList
        [ "initialize"
        , "ping"
        , "logging/setLevel"
        , "resources/subscribe"
        , "resources/unsubscribe"
        ]

{- | Methods whose results revision @2026-07-28@ calls cacheable: they
carry @ttlMs@ and @cacheScope@.
-}
cacheableMethods :: Set Text
cacheableMethods =
    Set.fromList
        [ "server/discover"
        , "tools/list"
        , "prompts/list"
        , "resources/list"
        , "resources/templates/list"
        , "resources/read"
        ]

{- | Whether the server advertises anything a @subscriptions\/listen@
request could subscribe to: @listChanged@ for tools, prompts or resources,
or @resources.subscribe@.
-}
hasSubscribableCapability :: ServerCapabilities -> Bool
hasSubscribableCapability ServerCapabilities{tools = t, prompts = p, resources = r} =
    or
        [ maybe False (\(ToolsCapability lc) -> lc == Just True) t
        , maybe False (\(PromptsCapability lc) -> lc == Just True) p
        , maybe
            False
            (\(ResourcesCapability lc sub) -> lc == Just True || sub == Just True)
            r
        ]

{- | Process a modern request whose @_meta@ has been validated (and, on
HTTP, whose headers have been checked), in the server state.  The caller
sets the request context ('modernRequestContext') and the current user
around it, and runs @mcp_handler_finalize@ afterwards.

The request is answered without touching 'mcp_server_initialized',
'mcp_client_capabilities' or 'mcp_log_level' (and the stdio transport does
not let it see or change the session context a legacy @initialize@
established).  The method set of the modern era is decided here, before
'processMethod' and its table of built-in methods are consulted:

* a method in 'removedInModernEra': @-32601@;
* @server\/discover@: 'discoverResult';
* @subscriptions\/listen@: @-32601@ unless 'hasSubscribableCapability' (a
  deliberate reading of the schema's @MethodNotFoundError@, which covers
  \"one gated behind a server capability the server did not advertise\":
  without @listChanged@ or @resources.subscribe@ there is nothing to
  listen to); then @-32602@ unless @params.notifications@ is an object
  whose known members have the schema's types (@toolsListChanged@,
  @promptsListChanged@, @resourcesListChanged@: booleans;
  @resourceSubscriptions@: an array of strings; a @null@ member counts as
  absent, unknown members are ignored); then 'ModernListen';
* anything else: the handlers, as 'processMethod' routes them (the
  'fallbackHandler' is consulted exactly when the library has no handler of
  its own for the method, e.g. for extension methods; never gated on
  initialization), with the
  result post-processed by 'modernResultValue' and errors by
  'modernErrorInfo'.  A result that is neither an object nor @null@ (e.g. an
  array returned by the 'fallbackHandler') ends the request with @-32603@,
  since every result of the revision is an object with a @resultType@.  A
  'ProcessClientInput' ends the request with 'clientInputUnsupported'.
-}
runModernRequest :: Text -> Aeson.Value -> StateT MCPServerState IO ModernOutcome
runModernRequest mthd params
    | mthd `Set.member` removedInModernEra = return (ModernReply (Left methodNotFound))
    | mthd == "server/discover" = do
        st <- get
        return $ ModernReply $ Right $ modernResultValue st mthd $ toJSON $ discoverResult st
    | mthd == "subscriptions/listen" = do
        caps <- gets mcp_server_capabilities
        lifetime <- gets mcp_listen_max_lifetime_ms
        return $ case params of
            _ | not (hasSubscribableCapability caps) -> ModernReply (Left methodNotFound)
            Aeson.Object o
                | Just (Aeson.Object f) <- KM.lookup "notifications" o -> case filterProblem f of
                    Nothing -> ModernListen lifetime
                    Just why -> invalidParams ("Invalid params: " <> why)
            _ -> invalidParams "Invalid params: params.notifications must be an object"
    | otherwise = do
        res <- processMethod True mthd params
        err_data <- takeErrorData res
        st <- get
        ModernReply <$> case res of
            ProcessSuccess v
                | isResultShape v -> return $ Right $ modernResultValue st mthd v
                | otherwise ->
                    return $
                        Left $
                            JSONRPCErrorInfo
                                iNTERNAL_ERROR
                                ( "The handler's result is not a JSON object, "
                                    <> "which a 2026-07-28 result must be"
                                )
                                Nothing
            ProcessRPCError code msg ->
                return $ Left $ modernErrorInfo $ JSONRPCErrorInfo code msg err_data
            ProcessServerError err ->
                return $ Left $ JSONRPCErrorInfo iNTERNAL_ERROR err Nothing
            ProcessClientInput ci_mthd _ _ -> do
                err <- clientInputUnsupported ci_mthd
                return (Left err)
  where
    methodNotFound = JSONRPCErrorInfo mETHOD_NOT_FOUND "Method not found" Nothing
    invalidParams msg = ModernReply (Left (JSONRPCErrorInfo iNVALID_PARAMS msg Nothing))
    -- The schema's SubscriptionFilter: three optional booleans and an
    -- optional list of resource URIs; unknown members are ignored, and a
    -- member given as null counts as absent (some clients send "not
    -- requested" that way).
    filterProblem f =
        case [ "params.notifications." <> k <> " must be " <> expected
             | (k, expected, ok) <-
                [ ("toolsListChanged", "a boolean", isBool)
                , ("promptsListChanged", "a boolean", isBool)
                , ("resourcesListChanged", "a boolean", isBool)
                , ("resourceSubscriptions", "an array of strings", isStrings)
                ]
             , Just v <- [KM.lookup (Key.fromText k) f]
             , v /= Aeson.Null
             , not (ok v)
             ] of
            (why : _) -> Just why
            [] -> Nothing
    isBool = \case
        Aeson.Bool _ -> True
        _ -> False
    isStrings = \case
        Aeson.Array a -> all (\case Aeson.String _ -> True; _ -> False) a
        _ -> False
    isResultShape = \case
        Aeson.Object _ -> True
        Aeson.Null -> True
        _ -> False

{- | The answer to @server\/discover@: 'sUPPORTED_PROTOCOL_VERSIONS' (the
stateless revision first, then the session-based one, negotiated with
@initialize@; only the first can be named in a request's @_meta@),
the server capabilities (with @extensions@), the instructions, and the
caching hints of the server state.
-}
discoverResult :: MCPServerState -> DiscoverResult
discoverResult st =
    let policy = mcp_cache_policy st "server/discover"
     in DiscoverResult
            { supportedVersions = sUPPORTED_PROTOCOL_VERSIONS
            , capabilities = mcp_server_capabilities st
            , instructions = mcp_instructions st
            , resultType = "complete"
            , ttlMs = max 0 (cache_ttl_ms policy)
            , cacheScope = cache_scope policy
            , _meta = Nothing
            }

{- | The message that ends a @subscriptions\/listen@ subscription on the
server's initiative (graceful closure): the JSON-RPC response to the
listen request, a complete result whose @_meta@ carries the
@io.modelcontextprotocol\/subscriptionId@ (the request's id) and the server
info.
-}
subscriptionClosure :: MCPServerState -> RequestId -> JSONRPCMessage
subscriptionClosure st req_id@(RequestId sub_id) =
    ResponseMessage $
        JSONRPCResponse rPC_VERSION req_id $
            modernResultValue st "subscriptions/listen" $
                object ["_meta" .= object [Key.fromText mETA_SUBSCRIPTION_ID .= sub_id]]

{- | The first message of a @subscriptions\/listen@ stream: a
@notifications\/subscriptions\/acknowledged@ notification for the request
with the given id, tagged with it in
@_meta[\"io.modelcontextprotocol\/subscriptionId\"]@, whose
@notifications@ filter is empty: the library delivers no change
notifications, so it agrees to none of the types a client asks for.
-}
subscriptionAcknowledgement :: RequestId -> JSONRPCMessage
subscriptionAcknowledgement (RequestId sub_id) =
    NotificationMessage $
        JSONRPCNotification rPC_VERSION "notifications/subscriptions/acknowledged" $
            object
                [ "_meta" .= object [Key.fromText mETA_SUBSCRIPTION_ID .= sub_id]
                , "notifications" .= object []
                ]

-- ---------------------------------------------------------------------------
-- Results and errors
-- ---------------------------------------------------------------------------

{- | Post-process the result of a modern request for the given method.  A
JSON @null@ result becomes @{}@; for an object result the library adds,
only where the result does not have them (only a raw result of the
'fallbackHandler' can have the first two; the typed results of the
built-in handlers have no such fields):

* @resultType: \"complete\"@;
* for a method in 'cacheableMethods' whose result is complete:
  @ttlMs@ and @cacheScope@ from @'mcp_cache_policy' method@ (@ttlMs@ at
  least @0@);
* @_meta[\"io.modelcontextprotocol\/serverInfo\"]@ ('mcp_implementation'),
  creating @_meta@ when there is none (a @_meta@ that is not an object is
  left alone).

Nothing else is changed: @_meta@ objects anywhere in the result stay as
they are (the legacy era flattens them with 'recurReplaceMeta').  A result
that is neither @null@ nor an object is returned unchanged.
-}
modernResultValue :: MCPServerState -> Text -> Aeson.Value -> Aeson.Value
modernResultValue st mthd = \case
    Aeson.Null -> modernResultValue st mthd (Aeson.Object KM.empty)
    Aeson.Object o ->
        let with_type = KM.insertWith keepOld "resultType" "complete" o
            complete = KM.lookup "resultType" with_type == Just "complete"
            with_cache
                | complete && mthd `Set.member` cacheableMethods =
                    KM.insertWith keepOld "ttlMs" (toJSON (max 0 (cache_ttl_ms policy))) $
                        KM.insertWith keepOld "cacheScope" (toJSON (cache_scope policy)) with_type
                | otherwise = with_type
            server_info = toJSON (mcp_implementation st)
            info_key = Key.fromText mETA_SERVER_INFO
            with_meta = case KM.lookup "_meta" with_cache of
                Nothing -> KM.insert "_meta" (object [info_key .= server_info]) with_cache
                Just (Aeson.Object m) ->
                    let m' = KM.insertWith keepOld info_key server_info m
                     in KM.insert "_meta" (Aeson.Object m') with_cache
                Just _ -> with_cache
         in Aeson.Object with_meta
    other -> other
  where
    policy = mcp_cache_policy st mthd
    keepOld _new old = old

{- | Make a handler's JSON-RPC error fit revision @2026-07-28@, which forbids
some codes:

* @-32002@ (resource not found up to @2025-11-25@, and the former
  \"server not initialized\") becomes @-32602@ (invalid params), the
  revision's code for a missing resource;
* @-32042@ (URL elicitation required, @2025-11-25@ only) and any other code
  from @-32099@ to @-32020@ that the revision does not define become
  @-32603@ (internal error).

The message and @data@ are kept.
-}
modernErrorInfo :: JSONRPCErrorInfo -> JSONRPCErrorInfo
modernErrorInfo info@(JSONRPCErrorInfo code msg err_data)
    | code == sERVER_NOT_INITIALIZED = JSONRPCErrorInfo iNVALID_PARAMS msg err_data
    | code >= -32099 && code <= -32020 && code `notElem` defined =
        JSONRPCErrorInfo iNTERNAL_ERROR msg err_data
    | otherwise = info
  where
    defined = [hEADER_MISMATCH, mISSING_REQUIRED_CLIENT_CAPABILITY, uNSUPPORTED_PROTOCOL_VERSION]

{- | The error a modern request ends with when its handler returns
'ProcessClientInput' with the given server-to-client method.  Revision
@2026-07-28@ has no server-to-client requests, and the library does not
support their replacement (multi round-trip requests) yet, so:

* when the method needs a client capability the request did not declare
  (@sampling@ for @sampling\/createMessage@, @elicitation@ for
  @elicitation\/create@, @roots@ for @roots\/list@): @-32021@ with
  @data.requiredCapabilities@ ('requireClientCapabilities');
* otherwise: @-32603@ (internal error) saying that the server cannot ask
  the client for input in this revision.
-}
clientInputUnsupported :: Text -> StateT MCPServerState IO JSONRPCErrorInfo
clientInputUnsupported ci_mthd = do
    missing <- case capabilityFor ci_mthd of
        Nothing -> return (Right Nothing)
        Just cap -> runExceptT' (missingClientCapabilities (object [cap .= object []]))
    return $ case missing of
        Right (Just caps) ->
            JSONRPCErrorInfo
                mISSING_REQUIRED_CLIENT_CAPABILITY
                "Missing required client capability"
                (Just (object ["requiredCapabilities" .= caps]))
        _ ->
            JSONRPCErrorInfo
                iNTERNAL_ERROR
                ( "The server needs the client to answer "
                    <> ci_mthd
                    <> ", which protocol version 2026-07-28 can only do with"
                    <> " multi round-trip requests; this server does not support them"
                )
                Nothing
  where
    capabilityFor = \case
        "sampling/createMessage" -> Just "sampling"
        "elicitation/create" -> Just "elicitation"
        "roots/list" -> Just "roots"
        _ -> Nothing
    runExceptT' :: MCPServerT a -> StateT MCPServerState IO (Either Text a)
    runExceptT' = runExceptT
