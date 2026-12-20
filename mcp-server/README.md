# mcp — MCP server for Haskell

[![mcp on Hackage](https://img.shields.io/hackage/v/mcp.svg)](https://hackage.haskell.org/package/mcp)

A complete server implementation of the
[Model Context Protocol (MCP)](https://modelcontextprotocol.io/) for Haskell,
built on Servant.

Serves two MCP protocol revisions side by side, on the same endpoint and
the same handlers: the session-based **2025-06-18** and the stateless
**2026-07-28** (see [Protocol revisions](#protocol-revisions)). Re-exports
the core protocol types from
[`mcp-types`](https://hackage.haskell.org/package/mcp-types) for convenience.

## Modules

- **`MCP.Server`** — Re-exports everything below for convenience.
- **`MCP.Server.Common`** — Transport-agnostic core: types, state management,
  request routing, `ProcessHandlers`, `ToolHandler` framework.
- **`MCP.Server.HTTP`** — Servant-based Streamable HTTP transports at the
  `/mcp` endpoint.  Provides both an authenticated API
  (`MCPAPI` / `mcpAPI`, scheme chosen via the `MCPAuth` type family, e.g.
  JWT) and a simple unauthenticated API (`SimpleHTTPAPI` / `simpleHttpApp`)
  for local development or use behind a reverse proxy.  Both are a Servant
  `Raw` endpoint over one request core (`MCP.Server.HTTP.Internal`) that
  decides status, headers and content type of every response.
- **`MCP.Server.Stdio`** — Stdio transport reading/writing JSON-RPC messages
  line-by-line, suitable for subprocess-based integrations.
- **`MCP.Server.Modern`** — The transport-independent part of revision
  `2026-07-28`: telling the eras apart, per-request `_meta`, `server/discover`,
  result post-processing. Applications do not need to import it.

## Install

```cabal
build-depends:
    base
  , servant
  , servant-server
  , servant-auth-server
  , aeson
  , mcp
```

If you only need the protocol types (e.g. for a client), depend on
[`mcp-types`](https://hackage.haskell.org/package/mcp-types) instead.

## Quick Start

```haskell
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

-- MyUser and greetSchema are placeholders for your own user type and
-- the tool's JSON input schema.

import Control.Concurrent.MVar (MVar, newMVar)
import MCP.Server
import Servant.Auth.Server (JWT)

-- Define your handler state and user types
type instance MCPHandlerState = ()
type instance MCPHandlerUser  = MyUser

-- Choose the servant-auth scheme(s) of the authenticated HTTP transport
type instance MCPAuth = '[JWT]

-- Create server state with capabilities
mkServerState :: IO (MVar MCPServerState)
mkServerState = do
  let impl = Implementation "my-server" "1.0.0" Nothing
      caps = ServerCapabilities
        { logging      = Nothing
        , prompts      = Nothing
        , resources    = Nothing
        , tools        = Just (ToolsCapability { listChanged = Nothing })
        , completions  = Nothing
        , experimental = Nothing
        , extensions   = Nothing
        }
      handlers = withToolHandlers myTools defaultProcessHandlers
  newMVar $ initMCPServerState () Nothing Nothing caps impl Nothing handlers

-- Define tools using the ToolHandler framework
myTools :: [ToolHandler]
myTools =
  [ toolHandler "greet" (Just "Say hello") greetSchema $ \_args ->
      return $ ProcessSuccess $ toolTextResult ["Hello!"]
  ]
```

### Choosing the authentication scheme (`MCPAuth`)

The authenticated HTTP transport (`MCPAPI` / `mcpAPI`) takes its
`servant-auth` scheme list from the `MCPAuth` type family, and the library
ships no instance for it. An application that serves `MCPAPI` **must**
provide exactly one `type instance MCPAuth = ...`; without it the call to
`serveWithContext` fails to compile with
`No instance for 'AreAuths MCPAuth ...'`.

Whatever `MCPAuth` lists, `servant-auth-server`'s `Auth` combinator itself
needs three things on every route: the Servant context must hold a
`CookieSettings` **and** a `JWTSettings`, and the user type (`MyUser` here)
must have a `ToJWT` instance. The combinator uses them to attach a session
cookie (the user encoded with `encodeJWT` and signed with the `JWTSettings`
key) to authenticated responses, even when no scheme reads cookies or JWTs.
Leaving either setting out fails with
`No instance for 'HasContextEntry ... JWTSettings'` (or `... CookieSettings`),
leaving out the instance with `No instance for 'ToJWT MyUser'`.

For JWT bearer tokens (what the library hard-coded before `MCPAuth` existed),
use `'[JWT]` as above. Besides `ToJWT`, `MyUser` then needs `FromJWT` (the
defaults of both go through `ToJSON` / `FromJSON`), and the `JWTSettings` key
is the one that verifies the tokens:

```haskell
import qualified Network.Wai.Handler.Warp as Warp
import Servant (Context (..), Proxy (..), serveWithContext)
import qualified Servant.Auth.Server as AuthServer

instance AuthServer.ToJWT MyUser
instance AuthServer.FromJWT MyUser

main :: IO ()
main = do
  state_var <- mkServerState
  key <- AuthServer.generateKey
  let ctx = AuthServer.defaultCookieSettings
              :. AuthServer.defaultJWTSettings key
              :. EmptyContext
  Warp.run 8080 $ serveWithContext (Proxy :: Proxy MCPAPI) ctx (mcpAPI state_var)
```

Any other scheme with a `servant-auth-server` `IsAuth` instance (for example
an opaque-token lookup) can be listed instead. Such a scheme **adds** the
entries named by its `AuthArgs` to the context; it does not replace the two
settings above, and `MyUser` still needs a `ToJWT` instance. When no JWT
scheme is used, that instance can be a dummy that puts nothing into the
session cookie, and the `JWTSettings` can be built from a freshly generated
key:

```haskell
import qualified Crypto.JWT as Jose  -- from the jose package

instance AuthServer.ToJWT MyUser where
  encodeJWT _ = Jose.emptyClaimsSet

type instance MCPAuth = '[MyTokenAuth]  -- instead of '[JWT]

-- with an 'IsAuth MyTokenAuth MyUser' instance whose AuthArgs is '[TokenStore]
main = do
  ...
  key <- AuthServer.generateKey
  let ctx = myTokenStore
              :. AuthServer.defaultCookieSettings
              :. AuthServer.defaultJWTSettings key
              :. EmptyContext
```

The stdio transport and `simpleHttpApp` do not use `MCPAuth` and need no
instance.

## Protocol revisions

| Revision     | Era    | How a client starts                                   | Responses on HTTP          |
|--------------|--------|-------------------------------------------------------|----------------------------|
| `2025-06-18` | legacy | `initialize`, then requests in a session              | SSE stream per request     |
| `2026-07-28` | modern | any request; every request carries `_meta` (optionally `server/discover` first) | one JSON object per request |

The server decides the era of every request on its own, so clients of both
revisions can use one server at the same time:

- A request is **modern** when its `params._meta` contains
  `io.modelcontextprotocol/protocolVersion`, or its method is
  `server/discover`. On HTTP a request is also modern when its
  `MCP-Protocol-Version` header names `2026-07-28` (such a request without
  `_meta` is told it is malformed instead of being served as legacy).
- Every other request is **legacy** and is served exactly as before: same
  routing, same bytes on the wire (except that a `null` result, such as the
  former answer to `logging/setLevel`, is now sent as `{}`). `initialize` is
  answered with `2025-06-18`. On HTTP, an `MCP-Protocol-Version` header must
  name `2025-06-18` or `2025-03-26` (tolerated, because the `2025-06-18`
  transport tells servers to assume it when the header is absent); anything
  else, `2025-11-25` included, is answered with `400`. Without the header
  nothing changes.

What a modern client sees:

- **Statelessness.** Every request is served from its own `_meta`
  (`protocolVersion` and `clientCapabilities` are required, `logLevel` is
  optional). The initialization flag and the client capabilities stored by
  a legacy client's `initialize` are neither read nor changed, nor is the
  log level of `logging/setLevel` (the server's own debug output on stdout
  still follows it, for both eras), and the `mcp_handler_init` hook does
  not run. `mcp_handler_finalize` runs after every request that reached the
  handlers (not after one rejected during validation). `getRequestContext`
  reports `ModernEra` and the request's own `_meta`.
- **`server/discover`** answers with `supportedVersions`
  (`["2026-07-28", "2025-06-18"]`: the stateless revision, which requests
  name in `_meta`, then the one `initialize` negotiates), the server
  capabilities (with `extensions`), the instructions and the caching hints.
  The `data.supported` of `-32022` is the same list; when a request names
  `2025-06-18` in `_meta`, the message says it is supported only through
  `initialize` and `data.initializeOnly` lists such revisions.
- **Results** carry `resultType: "complete"`, the server's identity in
  `_meta["io.modelcontextprotocol/serverInfo"]`, and on `server/discover`,
  `tools/list`, `prompts/list`, `resources/list`, `resources/templates/list`
  and `resources/read` the caching hints `ttlMs` and `cacheScope` from
  `mcp_cache_policy`. A result that already has one of these keeps it; the
  typed results of the built-in handlers have no such fields, so in practice
  only a raw result of the `fallbackHandler` (an extension method answering
  with its own `ttlMs`, `cacheScope` or `resultType: "task"`) can. A result
  that is neither an object nor `null` is answered with `-32603`. `_meta`
  objects (of results, tools, content blocks) are sent as `_meta`. (Legacy
  results keep the library's historic behaviour of merging `_meta` members
  into the enclosing object.)
- **Removed methods** — `initialize`, `ping`, `logging/setLevel`,
  `resources/subscribe`, `resources/unsubscribe` — are answered with
  `-32601`, as is any unknown method.
- **Tools**: an unknown tool is `-32602`; with `withToolHandlers`, a call
  that misses a required argument gets a tool result with `isError: true`
  that names the missing arguments (legacy clients keep getting `-32602`).
  `tools/list` keeps the order the tools were given in, on one page, so a
  request with a `cursor` gets `-32602` (in both eras). Parameters a tool's
  input schema marks with `x-mcp-header` have their `Mcp-Param-*` headers
  checked against the arguments (`-32020` on a mismatch); for a
  `tools/call` handler of your own, call `paramHeaderMismatch`. An
  annotation that breaks the specification's rules (not an HTTP token, on a
  parameter that is not `integer`, `string` or `boolean`, not reachable
  through `properties` alone, or differing from another only in case) is
  neither enforced nor published; `headerAnnotationProblems tools` lists
  them, so a test can assert there are none.
- **Errors** the revision forbids are not sent: a handler's `-32002` becomes
  `-32602`, `-32042` and other undefined codes from `-32099` to `-32020`
  become `-32603`. Use `resourceNotFound uri` for a missing resource (it picks
  the right code per era) and `requireClientCapabilities` /
  `rpcErrorWithData` for errors with `data`; the `data` is attached only to
  an error of the same request with the same code and message (so a
  declining fallback that stored data under the library's own `-32601`
  answer would see it attached), and is cleared at the end of every
  request step whatever its outcome, so it never reaches another
  request.
  `requireClientCapabilities` answers `-32021` in the modern era and
  `-32602`, which `2025-06-18` defines, to a legacy client whose
  capabilities are known (stdio).
- **`subscriptions/listen`**: when the server advertises nothing to subscribe
  to (`listChanged` on tools, prompts or resources, or
  `resources.subscribe`), `-32601`. This is a deliberate reading of the
  schema's `MethodNotFoundError`, which covers a method "gated behind a
  server capability the server did not advertise". Otherwise a request
  without a `notifications` object, or with a wrongly typed member of it
  (`toolsListChanged`, `promptsListChanged`, `resourcesListChanged`:
  booleans; `resourceSubscriptions`: strings), gets `-32602`, and an
  accepted stream is
  acknowledged with an empty filter (the library has no way to send change
  notifications yet), kept open with keep-alive comments every 15 seconds,
  and ended gracefully by the server (the JSON-RPC response to the listen
  request) after `mcp_listen_max_lifetime_ms` (default 30 minutes, `Nothing`
  for no limit; clients limit how often they reopen closed streams) unless the client closes it first. Each open stream holds a
  connection and a thread. On stdio only the acknowledgement is sent.

### Caching hints

```haskell
state = (initMCPServerState ...)
  { mcp_cache_policy = \method ->
      if method == "resources/read"
        then CachePolicy 60000 CachePrivate   -- contents depend on the caller
        else CachePolicy 300000 CachePublic   -- lists are the same for everyone
  }
```

`mcp_cache_policy` is asked for each cacheable method; the default,
`const defaultCachePolicy`, is `ttlMs: 0` and `cacheScope: "private"` for
all of them. That is conservative: `ttlMs: 0` is what clients assume for a
server that sends no hint, because the library cannot know how often an
application's lists and resources change and cannot notify clients when they
do; `"private"` keeps caches from being shared across authorization
contexts. Raise the TTL when the lists are static, and use `CachePublic`
only for results that are the same for every user. Legacy results never
carry the hints.

### Not supported yet

- Multi round-trip requests (`InputRequiredResult`, `inputResponses`,
  `requestState`). Server-to-client requests (`ProcessClientInput`) exist
  only for legacy clients; in a modern request a handler that returns
  `ProcessClientInput` ends the request with `-32021` (the client did not
  declare `sampling`, `elicitation` or `roots`) or `-32603`.
- Notifications on a response stream (`notifications/progress`,
  `notifications/message`) and change notifications on `subscriptions/listen`.
- Cancelling a running handler when the client closes the connection.
- JSON Schema in tool definitions beyond `type`, `properties` and
  `required` at the root (the `InputSchema` type models only those, so
  JSON Schema 2020-12 keywords such as `$defs`, `oneOf` or
  `additionalProperties` cannot be published); arguments are checked only
  for the presence of `required` keys, not validated against the schema;
  `outputSchema` and `structuredContent` are object-rooted.
- The authorization pieces listed below.

### What the application must do itself

- **OAuth protected-resource metadata and the `WWW-Authenticate` challenge.**
  The library serves no `/.well-known/oauth-protected-resource` document,
  and its `401` answers carry no `WWW-Authenticate` header; add both (for
  example in a WAI middleware) when clients discover the authorization
  server the way the MCP authorization specification describes.
- **Audience validation of tokens.** With `servant-auth`'s JWT scheme, set
  `audienceMatches` in the `JWTSettings` to accept only tokens issued for
  this server; the default accepts any audience.
- **Scopes and `403 insufficient_scope`.** The library has no notion of
  scopes and no `403` answer for handlers; check scopes in the handlers (via
  `getCurrentUser`) and answer with a tool error or a JSON-RPC error.
- **Origin policy for browsers.** The default, `OriginRejectAll`, refuses
  every request with an `Origin` header; choose a policy if browsers must
  reach the server (see below).

## HTTP behaviour

Both HTTP transports implement the Streamable HTTP transport at `/mcp`.
For every message, and for `2025-06-18` requests:

| Request                                                    | Response                                                 |
|------------------------------------------------------------|----------------------------------------------------------|
| `POST` with a JSON-RPC request                             | `200`, `text/event-stream`, the answer as an SSE event   |
| `POST` with a notification                                 | `202 Accepted`, no body                                  |
| `POST` with a response or error to a pending server request | `202 Accepted`, no body; wakes the waiting request       |
| `POST` with a response or error nobody waits for           | `400`, JSON-RPC error `-32600` without id                |
| `POST` with a body that is not JSON                        | `400`, JSON-RPC error `-32700`                           |
| `POST` with JSON that is not one JSON-RPC message, or with a `jsonrpc` other than `"2.0"` | `400`, JSON-RPC error `-32600` |
| `POST` with a `Content-Type` other than `application/json` | `415`                                                    |
| `POST` with an `Accept` that excludes `text/event-stream`  | `406`                                                    |
| `GET`, `DELETE`, any other method                          | `405`, `Allow: POST` (no standalone SSE stream)          |
| an `Origin` that `mcp_origin_policy` does not accept (by default, any `Origin`) | `403`                              |
| a path below `/mcp`                                        | `404`, checked first                                     |
| (authenticated transport) failed authentication            | `401`, checked right after the path, before all other rows |

A handler error (`ProcessServerError`, or `throwError` in `MCPServerT`) is
sent as JSON-RPC error `-32603` on the response stream. So is a client's
JSON-RPC error in answer to a server-to-client request (`ProcessClientInput`,
e.g. a declined sampling request): the original request ends with `-32603`,
the client's message, and the client's error object as `data`. The `403`,
`405` and `415` outcomes are decided before the request body is read.

A server-to-client request (`ProcessClientInput`) is sent on the response
stream with an id drawn at random from the operating system's
cryptographically secure source, uniform over the non-negative integers below
`2^53`, and the client answers it by `POST`ing a response or error with that
id (`202`). The id is the only thing that binds the answer to the waiting
request: the server does not check which user or connection answers, so on
the authenticated transport one user cannot guess another's pending id, but
anyone who learns it (from the stream itself, or a proxy or log that records
it) can answer or cancel that request while it waits. An answer whose id
matches no waiting request gets `400` and disturbs nothing.

The HTTP transports have no sessions, so they do not gate requests on
`initialize`: every request is processed whether or not a client has sent
`initialize`, and a server restart does not turn clients away. The stdio
transport, where one process serves one client, answers legacy requests
before `initialize` with `-32002`; modern requests are never gated.

For `2026-07-28` requests, after the path, authentication, `Origin`, method,
`Content-Type` and body checks above, in this order:

| Request                                                     | Response                                     |
|-------------------------------------------------------------|----------------------------------------------|
| `id` is `null`                                              | `400`, `-32600`, without an `id` member      |
| (any message whose id cannot be read — malformed JSON, a batch, no `method`, a response — sent with `MCP-Protocol-Version: 2026-07-28`) | `400`, without an `id` member |
| `_meta` without `protocolVersion` (a string)                | `400`, `-32602`                              |
| `MCP-Protocol-Version` missing or not the `_meta` version; `Mcp-Method` missing or not the method; `Mcp-Name` missing or not the tool / prompt name or resource URI (`tools/call`, `prompts/get`, `resources/read`; `=?base64?...?=` values are decoded first); any of them repeated with different values | `400`, `-32020` |
| a `tools/call` / `prompts/get` / `resources/read` body without a string `name` / `uri` | `400`, `-32602` |
| a protocol version other than `2026-07-28` (whatever the rest of `_meta` holds) | `400`, `-32022`, `data: {supported, requested}` |
| `_meta` without `clientCapabilities` (an object), or with an invalid `logLevel` | `400`, `-32602` |
| an `Accept` that excludes `application/json`                | `406`                                        |
| a result                                                    | `200`, `application/json`                    |
| `-32601` (unknown or removed method)                        | `404`, `application/json`                    |
| `-32020` (an `Mcp-Param-*` mismatch) or `-32021` (missing client capability) | `400`, `application/json` |
| any other JSON-RPC error                                    | `200`, `application/json`                    |
| an accepted `subscriptions/listen`                          | `200`, `text/event-stream`: the acknowledgement, keep-alive comments, and the closing response after the maximum lifetime |

Header names are compared case-insensitively, values case-sensitively after
trimming surrounding whitespace. Error messages quote client values
shortened to 64 characters. Notifications are answered with `202` in
both revisions.

### Origin validation

The MCP specification requires servers to validate the `Origin` header
against DNS rebinding attacks and to answer an invalid one with `403`.
`mcp_origin_policy` decides; requests without `Origin` (non-browser
clients) are never affected:

| Policy                         | A request with an `Origin` header             |
|--------------------------------|-----------------------------------------------|
| `OriginRejectAll` (default)    | `403`                                         |
| `OriginAllow predicate`        | served when the predicate accepts the value   |
| `OriginAllowAny`               | served (the behaviour before this release)    |

```haskell
-- browser pages on this machine (http/https, localhost, 127.0.0.1, [::1], any port)
state = (initMCPServerState ...) { mcp_origin_policy = OriginAllow loopbackOrigin }

-- a known web application
state = (initMCPServerState ...)
  { mcp_origin_policy = OriginAllow (`elem` ["https://app.example.com"]) }
```

`OriginAllowAny` is defensible only when every request must carry
credentials a browser does not attach on its own (a bearer token in
`Authorization`, no cookies or other ambient credentials). Comparing
`Origin` with the request's `Host` is no defence: under DNS rebinding the
browser sends the attacker's host name in both.

## Per-request context and custom methods

Inside a handler, `getCurrentUser` returns the authenticated user and
`getRequestContext` the context of the request being served: its protocol
era, the protocol version in effect, the client capabilities (typed, and the
raw JSON for members the types do not model), the requested log level and
the HTTP headers (unfiltered, so they include credentials such as the
`Authorization` header; `show` of the context redacts them, best-effort by
header name, so an application that receives credentials under other header
names must not rely on it). Each is `Nothing` when the transport does not
know it. For a `2026-07-28` request everything comes from the request's own
`_meta`. For a `2025-06-18` request the HTTP transports, which have no
sessions, report the headers and the `MCP-Protocol-Version` header but not
the client capabilities; the stdio transport reports what the client sent
with `initialize`.

```haskell
myTool _args = do
  mb_ctx <- getRequestContext
  let version = mb_ctx >>= request_protocol_version
  pure $ ProcessSuccess $ toolTextResult [maybe "unknown" id version]
```

Methods the library does not route itself, such as those of MCP extensions
(`skills/list`, `tasks/get`, ...), go to the optional `fallbackHandler`. It
gets the method name and the raw params, and returns `Just` a result or
`Nothing` to let the library answer as it would without it (normally
"method not found"):

```haskell
handlers = (withToolHandlers myTools defaultProcessHandlers)
  { fallbackHandler = Just $ \method params -> case method of
      "skills/list" -> pure $ Just $ ProcessSuccess $ object ["skills" .= ([] :: [Value])]
      _ -> pure Nothing
  }
```

Build the handlers from `defaultProcessHandlers` (or `withToolHandlers`) with
record updates, as above. A record written out as `ProcessHandlers { ... }`
that leaves `fallbackHandler` out still compiles, with only a
`-Wmissing-fields` warning, and then fails on every request, because the
library looks at `fallbackHandler` before routing anything. An
`MCPServerState` not built with `initMCPServerState` can fail the same way
(the changelog lists which fields are read when).

It is also consulted for a built-in method whose own handler is not set,
never for one whose handler is. Advertise what it serves with the
`extensions` map of `ServerCapabilities`, e.g.
`extensions = Just (Map.fromList [("io.modelcontextprotocol/skills", object [])])`,
and check that the client declared it with `requireClientCapabilities`,
which answers `-32021` otherwise:

```haskell
"skills/list" -> fmap Just $
  requireClientCapabilities
    (object ["extensions" .= object ["io.modelcontextprotocol/skills" .= object []]])
    (pure $ ProcessSuccess $ object ["skills" .= ([] :: [Value]), "ttlMs" .= (60000 :: Int)])
```

In a `2026-07-28` request the library adds `resultType`, the server info and
(for the cacheable methods) the caching hints only where the result does
not set them. A fallback result must be a JSON object (or `null`, sent as
`{}`); anything else is answered with `-32603` in a modern request.

A fully documented example server lives in
[`mcp-server/example/`](https://github.com/DPella/mcp/tree/main/mcp-server/example).

## Features

- **Three transports**: authenticated HTTP, simple unauthenticated HTTP, and stdio
- **Pluggable authentication** via `servant-auth-server` (authenticated HTTP
  transport); the application picks the scheme with `type instance MCPAuth = ...`,
  e.g. `'[JWT]`
- **Simple HTTP** for local development or behind a reverse proxy (`simpleHttpApp`)
- **Extensible handler framework**: `ProcessHandlers` record with optional
  handlers for each MCP method, plus a catch-all (`fallbackHandler`) for
  methods of MCP extensions
- **Per-request context**: `getCurrentUser` and `getRequestContext` (protocol
  era and version, client capabilities, log level, HTTP headers) inside
  every handler
- **Error helpers**: `requireClientCapabilities`, `resourceNotFound`,
  `rpcErrorWithData`
- **Origin policy** with a ready-made `loopbackOrigin` predicate; browser
  origins are refused by default
- **Tool helpers**: `ToolHandler`, `toolHandler`, `withToolHandlers`,
  `toolTextResult`, `toolTextError`
- **Server-to-client requests**: `ProcessClientInput` for sampling,
  elicitation, and other client callbacks on both transports (legacy
  revision only)
- **MCP 2025-06-18 and 2026-07-28** on the same endpoint, with
  `server/discover`, per-request metadata, header validation, caching hints
  and extensions for the stateless revision

## License

MPL-2.0
