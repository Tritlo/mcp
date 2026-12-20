# MCP — Model Context Protocol for Haskell

[![mcp on Hackage](https://img.shields.io/hackage/v/mcp.svg)](https://hackage.haskell.org/package/mcp)
[![mcp-types on Hackage](https://img.shields.io/hackage/v/mcp-types.svg)](https://hackage.haskell.org/package/mcp-types)

A complete implementation of the [Model Context Protocol (MCP)](https://modelcontextprotocol.io/) for Haskell, split into two packages:

- **`mcp-types`** — Pure protocol types with minimal dependencies (aeson, base, containers, text)
- **`mcp`** — Servant-based server (HTTP with pluggable `servant-auth` authentication, e.g. JWT; unauthenticated HTTP; stdio)

## Overview

This repository provides a type-safe implementation of the Model Context Protocol in Haskell. MCP is an open protocol that standardizes how applications provide context to Large Language Models (LLMs), enabling AI models to securely connect to data sources and tools.

## Features

- **Two Protocol Revisions on One Endpoint**: the session-based MCP `2025-06-18` and the
  stateless `2026-07-28`, told apart per request (a request whose `_meta` names a protocol
  version, or `server/discover`, is served statelessly); see `mcp-server/README.md`
- **Complete MCP Protocol Implementation**: All MCP message types, requests, responses, and notifications
- **Type-Safe Design**: Full Haskell type system integration with automatic JSON serialization via Aeson
- **HTTP Transport**: Servant-based Streamable HTTP server (SSE responses to `2025-06-18`
  requests, JSON responses with header validation to `2026-07-28` requests, `202` for
  notifications, `405` for `GET`, optional `Origin` validation); see
  `mcp-server/README.md`
- **Pluggable Authentication**: `servant-auth-server` schemes chosen via the `MCPAuth` type family (e.g. JWT);
  see `mcp-server/README.md` for what the application must add itself (protected-resource
  metadata, `WWW-Authenticate`, audience and scope checks)
- **Origin Validation by Default**: requests from browsers (with an `Origin` header) are refused
  unless `mcp_origin_policy` allows them, e.g. `OriginAllow loopbackOrigin`
- **Extensible Server Interface**: Configurable handler framework for implementing custom MCP servers,
  with a catch-all handler for the methods of MCP extensions, a per-request context
  (protocol era and version, client capabilities, log level, HTTP headers), an `extensions`
  map on capabilities, and caching hints configurable per method
- **Tool Framework**: Helper functions for defining tools with input validation and structured results

## Architecture

The implementation is organized into two packages:

### `mcp-types`

Core protocol types with minimal dependencies — suitable for building clients or alternative server implementations.

- **`MCP.Types`**: Core MCP data types (Content, Resource, Tool, Prompt, Capability, etc.)
- **`MCP.Protocol`**: JSON-RPC 2.0 message wrappers, all client/server request/response types, notification types
- **`MCP.Aeson`**: Custom Aeson parsing options

### `mcp`

Servant-based server implementation. Re-exports `MCP.Protocol` and `MCP.Types` for convenience.

- **`MCP.Server`**: Core server infrastructure with `MCPServerT` monad transformer, `ProcessHandlers` record, `ToolHandler` framework, authenticated Servant API (scheme chosen via `MCPAuth`), server state management and request routing
- **`MCP.Server.Modern`**: The stateless revision `2026-07-28` (era classification, per-request `_meta`, `server/discover`, result post-processing), shared by the transports

For OAuth 2.0 authorization in MCP clients, see [`oauth2-server`](https://hackage.haskell.org/package/oauth2-server).

## MCP Protocol Support

| Operation | Description | Status |
|-----------|-------------|--------|
| `initialize` | Start session and negotiate capabilities | `2025-06-18` only |
| `server/discover` | Supported versions, capabilities, instructions | `2026-07-28` |
| `subscriptions/listen` | Change-notification stream | `2026-07-28`: acknowledged, no notifications are sent |
| `ping` | Health check | `2025-06-18` only |
| `resources/list` | List available resources | Supported |
| `resources/templates/list` | List available resource templates | Supported |
| `resources/read` | Read resource contents | Supported |
| `resources/subscribe` | Subscribe to resource updates | `2025-06-18` only |
| `resources/unsubscribe` | Unsubscribe from resource updates | `2025-06-18` only |
| `prompts/list` | List available prompts | Supported |
| `prompts/get` | Get prompt with arguments | Supported |
| `tools/list` | List available tools | Supported |
| `tools/call` | Execute a tool | Supported |
| `completion/complete` | Auto-completion with context | Supported |
| `logging/setLevel` | Set logging level | `2025-06-18` only (`2026-07-28`: per-request `_meta`) |
| `sampling/createMessage` | Request LLM sampling | `2025-06-18` only (`2026-07-28` multi round-trip requests are not supported yet) |
| `roots/list` | List client root directories | `2025-06-18` only (as above) |
| `elicitation/create` | Request user input via forms | `2025-06-18` only (as above) |

Methods not listed (for example those of MCP extensions) can be served by the
catch-all `fallbackHandler` in both revisions.

## Install

For a server implementation, add `mcp` to your `build-depends`:

```cabal
build-depends:
    base
  , servant
  , servant-server
  , servant-auth-server
  , aeson
  , mcp
```

If you only need the protocol types (e.g. for a client), depend on `mcp-types` instead:

```cabal
build-depends:
    base
  , aeson
  , mcp-types
```

This project targets GHC 9.12 (see `cabal.project`).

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

## Example Server

A fully documented example server lives in `mcp-server/example/`. It demonstrates
every major feature: tools, resources, resource templates, prompts, completions,
logging, lifecycle hooks, JWT authentication, an extension served by the catch-all
handler, caching hints and a localhost-only Origin policy. It serves both
protocol revisions; with
`--simple-http --conformance` it also serves the fixtures of the official MCP
conformance suite (`npx @modelcontextprotocol/conformance server --url ...`).

### Run the example

```bash
cabal run mcp-example
```

The server starts on `http://localhost:8080/mcp` and prints a JWT bearer token to
stdout. Use it in the `Authorization` header for all requests:

```bash
# Initialize the session (replace $TOKEN with the printed token)
curl -s -X POST http://localhost:8080/mcp \
  -H 'Content-Type: application/json' \
  -H "Authorization: Bearer $TOKEN" \
  -d '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"curl","version":"1.0"}}}'

# Send initialized notification (answered with 202 Accepted, no body)
curl -s -X POST http://localhost:8080/mcp \
  -H 'Content-Type: application/json' \
  -H "Authorization: Bearer $TOKEN" \
  -d '{"jsonrpc":"2.0","method":"notifications/initialized","params":null}'

# List available tools
curl -s -X POST http://localhost:8080/mcp \
  -H 'Content-Type: application/json' \
  -H "Authorization: Bearer $TOKEN" \
  -d '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}'

# Call the add tool
curl -s -X POST http://localhost:8080/mcp \
  -H 'Content-Type: application/json' \
  -H "Authorization: Bearer $TOKEN" \
  -d '{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"add","arguments":{"a":17,"b":25}}}'
```

The same server speaks the stateless revision `2026-07-28` to clients that
put the protocol version and their capabilities in every request's `_meta`
(and mirror the version, the method and, for `tools/call`, the tool name in
headers). No `initialize` is needed, and the answer is a single JSON object:

```bash
curl -s -X POST http://localhost:8080/mcp \
  -H 'Content-Type: application/json' \
  -H 'Accept: application/json, text/event-stream' \
  -H "Authorization: Bearer $TOKEN" \
  -H 'MCP-Protocol-Version: 2026-07-28' \
  -H 'Mcp-Method: tools/call' \
  -H 'Mcp-Name: add' \
  -d '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"add","arguments":{"a":17,"b":25},"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}}}'
```

See `mcp-server/example/SKILL.md` for curl examples covering all 15 endpoints.

## Project Structure

```
mcp-types/               # Core protocol types package
├── src/MCP/
│   ├── Aeson.hs             # Custom Aeson parsing options
│   ├── Protocol.hs          # JSON-RPC protocol messages
│   └── Types.hs             # Core MCP data types
└── mcp-types.cabal

mcp-server/               # Server implementation package
├── src/MCP/
│   ├── Server.hs            # Re-exports Common, HTTP, and Stdio
│   └── Server/
│       ├── Common.hs        # Types, state, request routing, tool helpers
│       ├── HTTP.hs          # Servant-based HTTP transports (MCPAuth-authenticated and simple)
│       ├── HTTP/Internal.hs # The HTTP request core shared by both transports
│       ├── Modern.hs        # The stateless revision 2026-07-28, shared by the transports
│       └── Stdio.hs         # Stdio transport
├── test/
│   ├── Main.hs              # Test entry point
│   └── MCP/
│       ├── Integration.hs       # HTTP integration tests (hspec-wai)
│       ├── StdioIntegration.hs  # Stdio integration tests
│       ├── ModernEraSpec.hs     # Revision 2026-07-28 on HTTP and stdio
│       ├── TestServer.hs        # Test server configuration
│       └── TestUtils.hs         # Test utilities and request builders
├── example/
│   ├── Main.hs              # Example server (tools, resources, prompts, etc.)
│   ├── Conformance.hs       # Fixtures of the MCP conformance suite (--conformance)
│   ├── mcp-example.cabal    # Standalone cabal project
│   ├── mcp-config.json      # Claude Desktop MCP configuration template
│   └── SKILL.md             # Build, run, and test instructions
└── mcp.cabal
```

## Development

```bash
cabal build all
cabal test all
```

## License

MPL-2.0 — see `LICENSE` in this repository.

## References

- [Model Context Protocol Specification](https://modelcontextprotocol.io/)
- [MCP TypeScript SDK](https://github.com/modelcontextprotocol/typescript-sdk)
- [Official MCP Documentation](https://modelcontextprotocol.io/introduction)
