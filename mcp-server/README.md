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
- **`MCP.Server.HTTP`** — Servant-based HTTP transports with streaming SSE
  responses at the `/mcp` endpoint.  Provides both an authenticated API
  (`MCPAPI` / `mcpAPI`, scheme chosen via the `MCPAuth` type family, e.g.
  JWT) and a simple unauthenticated API (`SimpleHTTPAPI` / `simpleHttpApp`)
  for local development or use behind a reverse proxy.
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

A fully documented example server lives in
[`mcp-server/example/`](https://github.com/DPella/mcp/tree/main/mcp-server/example).

## Features

- **Three transports**: authenticated HTTP, simple unauthenticated HTTP, and stdio
- **Pluggable authentication** via `servant-auth-server` (authenticated HTTP
  transport); the application picks the scheme with `type instance MCPAuth = ...`,
  e.g. `'[JWT]`
- **Simple HTTP** for local development or behind a reverse proxy (`simpleHttpApp`)
- **Extensible handler framework**: `ProcessHandlers` record with optional
  handlers for each MCP method
- **Tool helpers**: `ToolHandler`, `toolHandler`, `withToolHandlers`,
  `toolTextResult`, `toolTextError`
- **Server-to-client requests**: `ProcessClientInput` for sampling,
  elicitation, and other client callbacks on both transports
- **MCP 2025-06-18**: Full protocol version support

## License

MPL-2.0
