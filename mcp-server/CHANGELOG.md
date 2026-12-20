# Changelog

## Unreleased

### Added
- Optional `Origin` validation for the HTTP transports: the new field
  `mcp_origin_validator :: Maybe (Text -> Bool)` of `MCPServerState`. When it
  is `Just allowed`, a request whose `Origin` header is present and not
  accepted by `allowed` (or not valid UTF-8) is answered with
  `403 Forbidden` before it is processed; requests without `Origin` pass. On
  the authenticated transport authentication is checked first. The default
  (`initMCPServerState`) is `Nothing`, so existing deployments are not
  restricted. The 2025-06-18 specification requires servers to validate
  `Origin` against DNS rebinding; set it for any server a browser can reach,
  and in particular restrict a `simpleHttpApp` server on localhost to
  localhost origins.
- `clientInputErrorInfo` in `MCP.Server.Common`: the error a request ends
  with when the client answers its server-to-client request with an error.
- Per-request context for handlers, read with
  `getRequestContext :: MCPServerT (Maybe RequestContext)` in the style of
  `getCurrentUser`. A `RequestContext` holds the protocol era of the request
  (`ProtocolEra`: `LegacyEra` or `ModernEra`), the protocol version in effect,
  the client capabilities (typed, and the raw JSON), the requested log level
  and the HTTP request headers; each is `Nothing` when unknown. Every
  transport sets it before a handler runs, including the continuation of a
  `ProcessClientInput`, and clears it afterwards, also when the handler
  fails or throws. In this version every request is `LegacyEra`; the HTTP
  transports fill in the headers and the `MCP-Protocol-Version` header's
  value (client capabilities are unknown there: there are no sessions), the
  stdio transport the version and capabilities of `initialize`. Also new:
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
- **Breaking, at run time only**: four records gained fields in this
  release: `ProcessHandlers` (`fallbackHandler`), `MCPServerState`
  (`mcp_origin_validator`, `mcp_request_context`) and `ServerCapabilities`
  (`extensions`, from `mcp-types`). Code that builds one of them with record
  syntax and leaves the new field out still compiles (GHC only warns, with
  `-Wmissing-fields`); the field is then an error that is thrown when it is
  read:
  - `fallbackHandler`: `processMethod` reads it before it routes anything, so
    **every** request fails, `initialize` and `ping` included (on stdio,
    every request that passes the initialization gate).
  - `mcp_origin_validator`: both HTTP transports read it first, so every
    HTTP request fails; stdio does not read it.
  - `extensions` of `ServerCapabilities`: read when the `initialize` result
    is encoded, so every `initialize` fails, and a stdio client can never
    initialize; other requests are unaffected.
  - `mcp_request_context`: the transports set it before each handler and
    put the previous value back afterwards without reading it, so nothing
    fails unless the application reads the field outside a request.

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
- `MCPServerState` has a new field, `mcp_origin_validator`.
  `initMCPServerState` keeps its arguments and sets it to `Nothing`; record
  updates keep compiling. Code that builds `MCPServerState` with record
  syntax must add `mcp_origin_validator = Nothing` (or a validator), and code
  that applies the constructor positionally must pass one more argument. To
  turn validation on:

  ```haskell
  state = (initMCPServerState ...)
    { mcp_origin_validator = Just (`elem` ["https://app.example.com"]) }
  ```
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
- `MCPServerState` has a new field, `mcp_request_context`.
  `initMCPServerState` keeps its arguments and sets it to `Nothing`; record
  updates keep compiling. Code that builds `MCPServerState` with record
  syntax adds `mcp_request_context = Nothing` (and `mcp_origin_validator`,
  whose absence makes every HTTP request fail at run time); building from
  `initMCPServerState` avoids both.
- Code that builds `MCPServerState` with record syntax must drop
  `mcp_pending_responses_next = ...`, and code that applies the constructor
  positionally must pass one argument fewer; `initMCPServerState` is
  unaffected. Clients must not assume that the ids of server-to-client
  requests are small or sequential.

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
