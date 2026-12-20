# Changelog

## 0.4.0.0

This release brings the library from MCP revision `2025-06-18` to serving
`2025-06-18` and the stateless `2026-07-28` side by side. It collects the
breaking changes of four steps: the configurable authentication scheme, the
rewritten HTTP transport core, the extension points (request context,
catch-all handler, `extensions`), and the new revision. Requires
`mcp-types` 0.2.

### Added
- **MCP revision `2026-07-28`** (the stateless, "modern" era), served next to
  `2025-06-18` on the same endpoint, by both HTTP transports and by stdio,
  with the same handlers. A request is modern when its `params._meta` names
  `io.modelcontextprotocol/protocolVersion` or its method is
  `server/discover` (on HTTP also when its `MCP-Protocol-Version` header
  names `2026-07-28`); every other request is served as before. For a modern
  request:
  - checked in this order: the `_meta` protocol version present and a
    string (`-32602`, HTTP `400`); on HTTP the headers against the body,
    `MCP-Protocol-Version`, `Mcp-Method`, and `Mcp-Name` for `tools/call`,
    `prompts/get` and `resources/read` (Base64 sentinel values decoded; a
    missing, mismatched, malformed or repeated-with-different-values header
    is `-32020` with `400`; a body without the string `name` / `uri` is
    `-32602`); the version (`-32022` with `data.supported` and
    `data.requested` and `400`, whatever else `_meta` lacks); the rest of
    `_meta` (`clientCapabilities` required, `logLevel` optional; `-32602`);
    on HTTP an `Accept` without `application/json` is `406`;
  - the `_meta` becomes the request context (`ModernEra`, version, typed and
    raw capabilities, log level, headers); nothing stored by a legacy
    `initialize` or `logging/setLevel` is read or changed, and
    `mcp_handler_init` does not run;
  - the answer is one JSON-RPC response with `Content-Type:
    application/json` (HTTP `404` for `-32601`, `400` for `-32020`, `-32021`,
    `-32022`, `200` otherwise); a request id of `null` is `-32600`, sent
    without an `id` member, and so is any other error whose id cannot be
    read when the `MCP-Protocol-Version` header names `2026-07-28`;
    messages quote client values shortened (`quoteClientValue`);
  - `server/discover` is answered by the library (`supportedVersions:
    ["2026-07-28", "2025-06-18"]`, the stateless revision first, capabilities
    with `extensions`, instructions, caching hints, server info); `-32022`
    reports the same list, and for a revision supported only through
    `initialize` says so and adds `data.initializeOnly`;
  - `initialize`, `ping`, `logging/setLevel`, `resources/subscribe` and
    `resources/unsubscribe` are `-32601`;
  - `subscriptions/listen` is `-32601` when the server advertises nothing to
    subscribe to (a deliberate reading of the schema's
    `MethodNotFoundError`), `-32602` without a `notifications` object, and
    `-32602` when a known member of it has the wrong type (`null` counts as
    absent), and otherwise
    acknowledged with an empty filter on an SSE stream with keep-alive
    comments every 15 seconds, which the server ends gracefully (the
    response to the listen request) after `mcp_listen_max_lifetime_ms`
    (default 30 minutes) unless the client closes it first; stdio sends the
    acknowledgement only;
  - results carry `resultType: "complete"`,
    `_meta["io.modelcontextprotocol/serverInfo"]`, and on the cacheable
    methods `ttlMs` and `cacheScope` from `mcp_cache_policy`, each only
    where the result does not have it (only a raw `fallbackHandler` result
    can); `_meta` objects stay `_meta`; a result that is neither an object
    nor `null` is `-32603`;
  - `withToolHandlers` checks the `Mcp-Param-*` headers of tools whose input
    schema marks parameters with `x-mcp-header` (`paramHeaderMismatch`,
    `-32020`); invalid annotations are neither enforced nor published
    (`headerAnnotationProblems`, `schemaHeaderAnnotationProblems`,
    `sanitizeHeaderAnnotations`);
  - the error codes the revision forbids are not sent: a handler's `-32002`
    becomes `-32602`, `-32042` and undefined codes from `-32099` to `-32020`
    become `-32603`;
  - a handler's `ProcessClientInput` ends the request with `-32021` (the
    client did not declare `sampling`, `elicitation` or `roots`) or `-32603`:
    the revision has no server-to-client requests, and multi round-trip
    requests are not supported yet.
- `MCP.Server.Modern`: what the transports share for the new revision
  (`requestEra`, `requestMetaVersion`, `parseRequestMeta`,
  `modernRequestContext`, `unsupportedVersionError`, `runModernRequest`,
  `discoverResult`, `subscriptionClosure`, `modernResultValue`,
  `modernErrorInfo`, `clientInputUnsupported`, ...). An internal, unstable
  interface, not re-exported by `MCP.Server`; applications do not need it.
- Caching hints by method: the `MCPServerState` field
  `mcp_cache_policy :: Text -> CachePolicy` (`CachePolicy` is a record of
  `cache_ttl_ms` and `cache_scope`; default `const defaultCachePolicy`,
  `0` and `CachePrivate`), sent as `ttlMs` and `cacheScope` on the cacheable
  results of modern requests.
- `mcp_listen_max_lifetime_ms :: Maybe Int` on `MCPServerState` (default
  30 minutes, `Nothing` for no limit): the longest a `subscriptions/listen`
  stream stays open on HTTP.
- Error helpers in `MCP.Server.Common`: `rpcErrorWithData` (a JSON-RPC error
  with `data`, carried in the new state field `mcp_error_data` together with
  the code and message it belongs to, attached by the transports, via
  `takeErrorData`, only when the request ends with exactly that error, and
  cleared at the end of every request step whatever its outcome,
  `withClearedErrorData`),
  `resourceNotFound` (`-32602` in the modern era, `-32002` in the legacy
  one, both with the URI in `data`), `requireClientCapabilities` and
  `missingClientCapabilities` (`-32021` with `data.requiredCapabilities` in
  the modern era; `-32602` with the same `data` for a legacy client whose
  capabilities are known, on stdio).
- HTTP header helpers in `MCP.Server.Common`: `requestHeaderValue` (every
  occurrence decoded, repeats with different values rejected),
  `decodeHeaderValue`, `paramHeaderMismatch`.
- `MCP.Server.HTTP.Internal`: `modernHeaderMismatch`, the re-exported
  `decodeHeaderValue`, and the `MCPEventStream` step `EventKeepAlive`.
- The example server advertises a vendor extension served by the
  `fallbackHandler`, sets caching hints by method, accepts only loopback
  browser origins, no longer advertises `listChanged` or `logging` (the
  library honours neither), and has a `--conformance` mode with the fixtures
  of the official MCP conformance suite (including an `x-mcp-header` tool).
- `Origin` validation for the HTTP transports: the `MCPServerState` field
  `mcp_origin_policy :: OriginPolicy` (`OriginRejectAll`, the default;
  `OriginAllow predicate`; `OriginAllowAny`) and the predicate
  `loopbackOrigin` (http and https on `localhost`, `127.0.0.1`, `[::1]`, any
  port). A request whose `Origin` header the policy does not accept (or
  that is not valid UTF-8) is answered with `403 Forbidden` before its body
  is read; requests without `Origin` pass. On the authenticated transport
  authentication is checked first. Both revisions require servers to
  validate `Origin` against DNS rebinding; see Changed for the default.
- `clientInputErrorInfo` in `MCP.Server.Common`: the error a request ends
  with when the client answers its server-to-client request with an error.
- Per-request context for handlers, read with
  `getRequestContext :: MCPServerT (Maybe RequestContext)` in the style of
  `getCurrentUser`. A `RequestContext` holds the protocol era of the request
  (`ProtocolEra`: `LegacyEra` or `ModernEra`), the protocol version in effect,
  the client capabilities (typed, and the raw JSON), the requested log level
  and the HTTP request headers; each is `Nothing` when unknown. Every
  transport sets it before a handler runs, including the continuation of a
  `ProcessClientInput`, and restores the previous context afterwards (none,
  between requests), also when the handler fails or throws. For a legacy request the HTTP transports fill in the
  headers and the `MCP-Protocol-Version` header's value (client
  capabilities are unknown there: there are no sessions), the stdio
  transport the version and capabilities of `initialize`; a modern request's
  context comes from its `_meta` (see above). Also new:
  `redactCredentialHeaders` (the `Show` instance of `RequestContext` uses it,
  as the headers include credentials such as `Authorization`; the field
  itself is unfiltered, and the redaction is best-effort by header name),
  `legacyRequestContext`, `withRequestContext` (for applications that call
  `processMethod` directly; it restores the previous context on exit, so it
  nests), `MCP.Server.HTTP.Internal.httpRequestContext` and the
  `MCPServerState` field `mcp_request_context`. The stdio transport
  keeps what `initialize` established in its own loop, not in
  `MCPServerState`.
- `mcp` depends on `case-insensitive` directly (it already did through
  `http-types`), for the case-insensitive header names in
  `redactCredentialHeaders`.
- Catch-all method handler: the new field `fallbackHandler :: Maybe (Text ->
  Value -> MCPServerT (Maybe (ProcessResult Value)))` of `ProcessHandlers`.
  It receives the method name and raw params of every request the library
  has no handler for (methods it does not know, such as those of MCP
  extensions like `skills/list` or `tasks/get`, and built-in methods whose
  own handler is `Nothing`) and answers it with `Just` a result, or declines
  with `Nothing`, in which case the request is answered as before: `-32601`
  (method not found), or, for a built-in method whose handler is unset and
  whose params are malformed, `-32602` (invalid params). It never shadows a
  built-in method whose handler is set, nor `initialize`, `ping` and
  `logging/setLevel`; on stdio the initialization gate applies to it. It
  runs in `MCPServerT` with `getCurrentUser` and `getRequestContext`
  available, on both HTTP
  transports and stdio, and its results are post-processed like the
  built-in ones. `defaultProcessHandlers` leaves it `Nothing`, so nothing
  changes until an application sets it.
- `ServerCapabilities` and `ClientCapabilities` (from `mcp-types`) have an
  `extensions` map for MCP extensions (revision `2026-07-28`), omitted from
  the JSON when `Nothing`; an `extensions` member that is not an object
  decodes as `Nothing`, so such a client still initializes. See the
  `mcp-types` changelog.
- `newServerRequestId :: IntMap a -> IO Int` in `MCP.Server.Common`: draws
  the id of a server-to-client request (see Fixed).

### Changed
- **Breaking**: browsers are refused by default. A server built with
  `initMCPServerState` answers every request that carries an `Origin`
  header with `403` (`OriginRejectAll`); requests without `Origin`
  (non-browser clients, e.g. most MCP clients and SDKs) are unaffected.
  Before, no `Origin` was checked unless a validator was set.
- **Breaking** for code written against the development branches of this
  release (0.3.2.0 had neither field): `mcp_origin_validator :: Maybe (Text
  -> Bool)` is replaced by `mcp_origin_policy :: OriginPolicy`
  (`Nothing` becomes `OriginAllowAny`, `Just p` becomes `OriginAllow p`),
  and `mcp_cache_ttl_ms` / `mcp_cache_scope` by `mcp_cache_policy`
  (`mcp_cache_ttl_ms = t, mcp_cache_scope = s` becomes
  `mcp_cache_policy = const (CachePolicy t s)`).
- A legacy HTTP message whose `MCP-Protocol-Version` header names a revision
  other than `2025-06-18` (what `initialize` negotiates) or `2025-03-26`
  (tolerated, as the `2025-06-18` transport tells servers to assume it when
  the header is absent) is answered with `400` and JSON-RPC error `-32600`
  (`data.supported: ["2025-06-18"]`, `data.requested`), as `2025-06-18`
  requires; so is a header repeated with different values. Without the
  header nothing changes. A header that names `2026-07-28` makes the
  request modern (a request without `_meta` is then `-32602`); a JSON-RPC
  response POSTed with it is `400`.
- Legacy `logging/setLevel` answers `{}` instead of `null` (clients built on
  the TypeScript SDK dropped the `null` response and timed out), and the
  transports send any legacy handler's `null` result as `{}`
  (`legacyResultValue`).
- `withToolHandlers` answers a `tools/list` with a `cursor` with `-32602`
  (it never issues one) in both eras.
- `withToolHandlers`: a modern request that misses required arguments gets a
  tool result with `isError: true` naming them; legacy requests (and direct
  `processMethod` calls without a request context) keep getting `-32602`.
- The legacy transports attach `mcp_error_data` as the `data` of a
  `ProcessRPCError`; it is only set by the new helpers, so existing handlers
  send the same bytes as before.
- **Breaking** (`MCP.Server.HTTP.Internal`): `MCPEventStream` has a new
  constructor, `EventKeepAlive`; code that consumes a stream by pattern
  matching must handle it (write an SSE comment).
- `mcp` depends on `base64-bytestring` (`>=1.2 && <1.3`) to decode Base64
  header values; it was already a transitive dependency through `jose`.
- **Breaking**: the authentication scheme of the authenticated HTTP transport
  (`MCPAPI` / `mcpAPI`) is no longer hard-coded to JWT. `MCPAPI` now uses
  `Auth MCPAuth MCPHandlerUser`, where `MCPAuth :: [Type]` is a new open type
  family exported from `MCP.Server.Common` (and `MCP.Server`). The library
  provides no instance, so any scheme with a `servant-auth-server` `IsAuth`
  instance can be plugged in (for example an opaque-token lookup). Whatever
  the scheme, `servant-auth-server`'s `Auth` combinator still requires a
  `CookieSettings` and a `JWTSettings` in the Servant context and a `ToJWT`
  instance for `MCPHandlerUser` (a dummy one when no JWT scheme is used); a
  custom scheme adds the context entries its `AuthArgs` name. The READMEs,
  haddocks and package description document the new requirement.
- **Breaking**: both HTTP transports are now a Servant `Raw` endpoint at
  `/mcp` that hands every request to one core,
  `MCP.Server.HTTP.Internal.handleMCPHTTPRequest`. The core receives the
  method, headers and body (`MCPHTTPRequest`) and returns status, headers and
  body (`MCPHTTPResponse`), so the library, not Servant's content
  negotiation, decides every response. Types:
  - `MCPAPI = "mcp" :> Auth MCPAuth MCPHandlerUser :> Raw` (was a `StreamPost`
    and a `StreamGet` route); `mcpAPI` keeps its type
    `MVar MCPServerState -> Server MCPAPI`, which now unfolds to
    `AuthResult MCPHandlerUser -> Tagged Handler Application`.
  - `SimpleHTTPAPI = "mcp" :> Raw`; `simpleHttpApp` is unchanged.
  - `handleMCPRequest :: MVar MCPServerState -> AuthResult MCPHandlerUser ->
    Tagged Handler Application` (was a `StreamPost` handler taking the
    decoded `JSONRPCMessage`).
  - Removed `handleMCPEvents` (the `GET` handler) and
    `MCP.Server.HTTP.Internal.handleMCPRequestCore`; added
    `MCPHTTPRequest`, `MCPHTTPResponse`, `MCPHTTPBody`, `MCPEventStream`,
    `handleMCPHTTPRequest`, `mcpHTTPApplication`, `mcpHTTPResponseToWai`
    and `renderSSEEvent` to `MCP.Server.HTTP.Internal`. `JSONRPCFrame` and
    `JSONRPCEvent` stay.
  - `mcp` now depends on `http-types` directly (it already did through
    `servant` and `wai`).
- **Breaking**: `mcp_pending_responses` is now
  `IntMap (MVar (Either JSONRPCErrorInfo Aeson.Value))` (was
  `IntMap (MVar Aeson.Value)`), so a client's error answer can reach the
  waiting request. `MCP.Server.HTTP.Internal.MCPHTTPRequest`'s
  `mcp_http_body` is the action that reads the body
  (`IO ByteString`), and `MCPEventStream` has a new `EventScoped` step.
- The HTTP transports follow the Streamable HTTP transport of MCP
  `2025-06-18` where they deviated from it:
  - A `POST`ed notification, or a response or client error that answers a
    pending server-to-client request, is answered with
    `202 Accepted` and no body (was `200` with an SSE event carrying a
    made-up `"ok"` notification, or an empty stream, or `400` for a client
    error). A response to a server-to-client request (`ProcessClientInput`)
    still wakes the request waiting for it; a response that no request waits
    for is answered with `400` and a JSON-RPC error without id (was a stream
    aborted after `200`).
  - A body that is not JSON is answered with `400` and JSON-RPC error
    `-32700`; JSON that is not a single JSON-RPC message, a request with a
    wrong `jsonrpc` version or with an invalid `id`, with `400` and `-32600`
    (was `400` with a plain-text or Servant-generated body).
  - `GET`, `DELETE` and every other method but `POST` are answered with
    `405 Method Not Allowed` and `Allow: POST`; the server offers no
    standalone SSE stream (`GET` used to return `200` with an empty stream).
  - A `ProcessServerError` is sent as JSON-RPC error `-32603` (internal
    error) on the response stream, also when it comes from the continuation
    of a `ProcessClientInput`; the stream used to be aborted after its `200`
    had been sent.
  - On the authenticated route, after the path check (`404` for paths below
    `/mcp`), authentication comes first: an unauthenticated request gets
    `401` whatever its method, `Origin`, content type or body (unauthenticated malformed bodies used to get `400`/`415`, other
    methods `405`). The `401` bodies are unchanged.
  - Unchanged: a request is answered with `200` and an SSE stream whose
    frames are byte-for-byte what they were; a wrong or missing
    `Content-Type` gets `415`; an `Accept` header that excludes
    `text/event-stream` gets `406`; a path below `/mcp` gets `404`.
- The HTTP transports no longer gate requests on `initialize`. They have no
  sessions, so the process-wide `mcp_server_initialized` flag was wrong
  there: one client's `initialize` opened the server for every client, and
  after a restart every connected client got `-32002` until some client sent
  `initialize` again. They now call `processMethod True`, so every request is
  processed whether or not `initialize` was seen. This is a lifecycle check,
  not access control: the authenticated transport still authenticates every
  request. `initialize` still sets `mcp_server_initialized`, and that flag
  still decides when `mcp_handler_init` runs. The stdio transport, where one
  process serves one client, keeps the gate. `processMethod`'s signature is
  unchanged; its haddock describes how each transport passes the flag.
- **Breaking**: the `mcp_pending_responses_next` field of `MCPServerState`
  is removed; it held the counter the ids of server-to-client requests came
  from, and has no use now that they are random (see Fixed). `mcp` now
  depends on `entropy`.
- **Breaking, at run time only**: records that gained fields in this
  release still compile when code builds them with record syntax and
  leaves a new field out (GHC only warns, with `-Wmissing-fields`); the
  field is then an error that is thrown when it is read:
  - `ProcessHandlers.fallbackHandler`: `processMethod` reads it before it
    routes anything, so **every** request that reaches the handlers fails,
    in both eras, `initialize` and `ping` included (on stdio, every request
    that passes the initialization gate).
  - `MCPServerState.mcp_origin_policy`: both HTTP transports read it first,
    so every HTTP request fails; stdio does not read it.
  - `MCPServerState.mcp_cache_policy`: read for `server/discover` and for
    the results of the other cacheable modern requests (`tools/list`,
    `prompts/list`, `resources/list`, `resources/templates/list`,
    `resources/read`), which then fail.
  - `MCPServerState.mcp_listen_max_lifetime_ms`: read when an HTTP
    `subscriptions/listen` stream starts waiting, so every such stream
    breaks right after its acknowledgement.
  - `ServerCapabilities.extensions` (from `mcp-types`): read when the
    capabilities are encoded, so every `initialize` and every
    `server/discover` fails, and a stdio client can never initialize.
  - `MCPServerState.mcp_request_context` and `mcp_error_data`: the
    transports set them before each handler runs and never inspect the
    value they found, so nothing fails unless the application reads them
    outside a request.

  Build these values from `defaultProcessHandlers` (or `withToolHandlers`)
  and `initMCPServerState` with record updates, which give every new field
  its default, and treat `-Wmissing-fields` as an error.

### Fixed
- **Security**: server-to-client requests (`ProcessClientInput`) were
  numbered by a counter starting at 0, and on the HTTP transports an answer
  is matched to the waiting request by its id alone. On the authenticated
  transport any user with a valid token could therefore answer, or cancel
  with an error, another user's pending request by guessing a small id (and
  learn from `202` versus `400` which ids were pending). The id of every
  server-to-client request, on HTTP and stdio, is now drawn by
  `newServerRequestId` from the operating system's cryptographically secure
  random source (the `entropy` package), uniformly from the non-negative
  integers below `2^53` (exact in every JSON client), and drawn again if it
  collides with a pending one. The id is the capability: there is still no
  check of who answers, so anyone who learns a pending id (from the stream,
  or a proxy or log that records it) can answer that request.
- `withToolHandlers` answers a `tools/call` for an unknown tool name with
  JSON-RPC error `-32602` (invalid params), as the `2025-06-18` specification
  shows, instead of `-32601` (method not found). The message text
  (`Tool not found: <name>`) is unchanged.
- A client's JSON-RPC error in answer to a server-to-client request
  (`ProcessClientInput`) no longer leaves the HTTP request waiting forever:
  it ends the request with `-32603` (`clientInputErrorInfo`); stdio answers
  the same case the same way (it used to send `-32603` with only the
  client's message). The entry in `mcp_pending_responses` is now removed
  when the answer arrives, when the response stream ends, or when the thread
  serving it receives an exception; it used to stay when the stream ended
  without an answer. Known limitation: a client that disconnects silently
  while the server waits is not detected under Warp, so its entry and the
  waiting thread stay until an answer arrives; a wait timeout or keep-alive
  writes would be needed and are not part of this release.
- The HTTP transports decide `403`, `405` and `415` before reading the
  request body, and reject notifications, responses and errors whose
  `jsonrpc` is not `"2.0"` with `400` / `-32600` (requests already were).

### Migration
- `MCPServerState` fields, all changes since 0.3.2.0: five new fields,
  `mcp_origin_policy` (`OriginRejectAll`), `mcp_request_context`
  (`Nothing`), `mcp_cache_policy` (`const defaultCachePolicy`),
  `mcp_error_data` (`Nothing`) and `mcp_listen_max_lifetime_ms`
  (`Just 1800000`); one removed field, `mcp_pending_responses_next`; and
  `mcp_pending_responses` has a new type (see below).
  `initMCPServerState` keeps its arguments and sets the new fields to the
  values shown, and record updates keep compiling. Code that builds the
  record with record syntax adds the five fields and drops
  `mcp_pending_responses_next` (a left-out new field still compiles and
  fails at run time, see Changed); positional construction passes four
  more arguments.
- Browsers: if browser pages must reach the server, choose an `Origin`
  policy, e.g. pages on this machine or a known web application:

  ```haskell
  state = (initMCPServerState ...) { mcp_origin_policy = OriginAllow loopbackOrigin }
  state = (initMCPServerState ...)
    { mcp_origin_policy = OriginAllow (`elem` ["https://app.example.com"]) }
  ```

  To restore the previous behaviour (every `Origin` accepted), set
  `mcp_origin_policy = OriginAllowAny`. That is defensible only when every
  request must carry credentials a browser does not attach on its own (a
  bearer token in `Authorization`, no cookies or other ambient
  credentials), so that a page from another origin cannot make an
  authenticated request.
- Nothing is needed to serve modern clients: existing handlers are reached
  by both eras. Things to check:
  - handlers that answer a missing resource or prompt with a code of their
    own: use `resourceNotFound`, or `-32602`, which both revisions accept;
  - handlers that return `ProcessClientInput`: modern clients cannot answer
    it (see above);
  - `mcp_handler_init` does not run for modern clients: initialise the
    handler state in `initMCPServerState`, and use `getCurrentUser` for
    identity;
  - set `mcp_cache_policy` when your tool, prompt and resource lists are
    static (e.g. `const (CachePolicy 300000 CachePublic)`), with
    `CachePublic` only for results that are the same for every user;
  - advertising `listChanged` (or `resources.subscribe`) makes the server
    accept `subscriptions/listen` streams, which never carry a notification
    and hold a connection and a thread for up to
    `mcp_listen_max_lifetime_ms`; advertise only what you honour.
- `takeErrorData` takes the request's result (the data is returned only for
  the error it was set for); `mcp_error_data` holds the code and message
  with the data.
- Applications serving `MCPAPI` must add exactly one instance. To keep the
  previous JWT behaviour (with `DataKinds` and `TypeFamilies` enabled):

  ```haskell
  import Servant.Auth.Server (JWT)

  type instance MCPAuth = '[JWT]
  ```

  Without it, `serveWithContext (Proxy @MCPAPI) ...` fails to compile with
  `No instance for 'AreAuths MCPAuth ...'`. Applications that only use the
  stdio transport or `simpleHttpApp` need no instance.
- Applications that switch to a custom scheme keep `CookieSettings` and
  `JWTSettings` in the context and keep a `ToJWT` instance for the user
  type; it can be `encodeJWT _ = emptyClaimsSet`. Dropping either setting
  fails with `No instance for 'HasContextEntry ... JWTSettings'` (or
  `... CookieSettings`), dropping the instance with `No instance for 'ToJWT ...'`.
- Code that only serves `MCPAPI` with `serveWithContext` or
  `hoistServerWithContext ... (mcpAPI state)`, or calls `simpleHttpApp`,
  compiles unchanged. Code that called `handleMCPEvents` or
  `handleMCPRequestCore`, or took the old route structure apart
  (`postHandler :<|> getHandler`), must use `mcpAPI`, `simpleHttpApp` or
  `MCP.Server.HTTP.Internal.mcpHTTPApplication` instead.
- Clients that treated the `200` + `"ok"` reply to a notification as success
  must accept `202` (every Streamable HTTP client does).
- With the `initialize` gate gone on HTTP, a request can reach a handler
  before `mcp_handler_init` has ever run, and after a server restart the hook
  does not run again until some client sends `initialize`. Applications that
  relied on the gate to guarantee initialised handler state must not rely on
  it on HTTP: initialise the state in `initMCPServerState`, or have handlers
  cope with uninitialised state (stdio still enforces the gate).
- Code that reads `mcp_pending_responses` or fills its `MVar`s must use
  `Right result` for a result and `Left errorInfo` for a client error.
- `ServerCapabilities` has a new field, `extensions`. Code that builds it
  with record syntax adds `extensions = Nothing` (the JSON sent to clients is
  then unchanged); without it, it compiles with a `-Wmissing-fields`
  warning and every `initialize` fails at run time. Positional construction
  takes one more argument.
- `ProcessHandlers` has a new field, `fallbackHandler`. Code that starts from
  `defaultProcessHandlers` (or `withToolHandlers`) and sets fields with record
  updates keeps compiling and working; code that applies the
  `ProcessHandlers` constructor positionally passes one more argument
  (`Nothing`). Code that builds `ProcessHandlers { ... }` in record syntax
  with only the ten earlier fields still compiles, with nothing but a
  `-Wmissing-fields` warning, and then fails on **every** request, because
  `processMethod` reads `fallbackHandler` before routing anything: add
  `fallbackHandler = Nothing`, or better, build the record as
  `defaultProcessHandlers { ... }` so that fields added later get their
  defaults too.
- Clients must not assume that the ids of server-to-client requests are
  small or sequential: they are random integers below `2^53`.

## 0.3.2.0

### Fixed
- Use the authenticated user from each HTTP request when processing JWT-authenticated
  MCP requests.

## 0.3.1.0

### Added
- Simple unauthenticated HTTP transport (`SimpleHTTPAPI` / `simpleHttpApp`) in
  `MCP.Server.HTTP`, for local development or use behind a reverse proxy.
- `MCP.Server.HTTP.Internal`: shared handler core factored out of the HTTP
  transport, eliminating duplication between the JWT and simple transports.
- `--simple-http` flag in the example server.
- Integration tests for the simple HTTP transport.

## 0.3.0.1

### Added
- Protocol types extracted into `mcp-types`; server remains as `mcp`.
- `MCP.Server.Common`: transport-agnostic types, state, request routing, and tool helpers.
- `MCP.Server.HTTP`: Servant-based HTTP transport with JWT authentication and SSE responses.
- `MCP.Server.Stdio`: stdio transport reading/writing JSON-RPC messages line-by-line.
- `MCP.Server`: re-exports all three submodules for backwards compatibility.
- Re-exports `MCP.Protocol` and `MCP.Types` from `mcp-types` for convenience.
- Integration test suite covering both HTTP and stdio transports.

### Migration
- Change `import MCP` to `import MCP.Server`.
- If you only need types, depend on `mcp-types` instead of `mcp`.
