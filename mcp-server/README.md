# mcp — MCP server for Haskell

[![mcp on Hackage](https://img.shields.io/hackage/v/mcp.svg)](https://hackage.haskell.org/package/mcp)

A complete server implementation of the
[Model Context Protocol (MCP)](https://modelcontextprotocol.io/) for Haskell,
built on Servant.

Implements MCP protocol version **2025-06-18**. Re-exports the core protocol types from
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
        , tools        = Just (ToolsCapability { listChanged = Just True })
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

## HTTP behaviour

Both HTTP transports implement the Streamable HTTP transport of MCP
`2025-06-18` at `/mcp`:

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
| an `Origin` that `mcp_origin_validator` rejects            | `403`                                                    |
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
transport, where one process serves one client, answers requests before
`initialize` with `-32002`.

### Origin validation

The MCP specification requires servers to validate the `Origin` header
against DNS rebinding attacks. Validation is off by default; turn it on for
any server a browser can reach (including one on `localhost`):

```haskell
state = (initMCPServerState ...)
  { mcp_origin_validator = Just (`elem` ["https://app.example.com"]) }
```

A request whose `Origin` is present and not accepted is answered with `403`;
requests without `Origin` (non-browser clients) pass.

An unauthenticated local server is exactly the DNS-rebinding case this
requirement is about, so a `simpleHttpApp` deployment on `localhost` should
set a validator restricted to localhost origins, for example:

```haskell
-- http or https, localhost / 127.0.0.1 / [::1], any port or none
localOnly :: Text -> Bool
localOnly o = or
  [ o == base || (base <> ":") `T.isPrefixOf` o
  | scheme <- ["http://", "https://"]
  , host <- ["localhost", "127.0.0.1", "[::1]"]
  , let base = scheme <> host
  ]
```

## Per-request context and custom methods

Inside a handler, `getCurrentUser` returns the authenticated user and
`getRequestContext` the context of the request being served: its protocol
era, the protocol version in effect, the client capabilities (typed, and the
raw JSON for members the types do not model), the requested log level and
the HTTP headers (unfiltered, so they include credentials such as the
`Authorization` header; `show` of the context redacts them, best-effort by
header name, so an application that receives credentials under other header
names must not rely on it). Each is `Nothing` when the transport does not
know it: the HTTP transports have no sessions, so they report the headers and the
`MCP-Protocol-Version` header but not the client capabilities; the stdio
transport reports what the client sent with `initialize`.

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

It is also consulted for a built-in method whose own handler is not set,
never for one whose handler is. Advertise what it serves with the
`extensions` map of `ServerCapabilities`, e.g.
`extensions = Just (Map.fromList [("io.modelcontextprotocol/skills", object [])])`.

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
  version, client capabilities, HTTP headers) inside every handler
- **Tool helpers**: `ToolHandler`, `toolHandler`, `withToolHandlers`,
  `toolTextResult`, `toolTextError`
- **Server-to-client requests**: `ProcessClientInput` for sampling,
  elicitation, and other client callbacks on both transports
- **MCP 2025-06-18**: Full protocol version support

## License

MPL-2.0
