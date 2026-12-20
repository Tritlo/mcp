# Changelog

## Unreleased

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
