# Changelog

## mcp 0.4.0.0, mcp-types 0.2.0.0 — two protocol revisions

### Changed
- The server serves MCP revision `2026-07-28` (stateless: every request
  carries its protocol version and client capabilities in `_meta`) next to
  `2025-06-18` on the same endpoint and handlers. Authentication is a
  configurable `servant-auth` scheme (`MCPAuth`), the HTTP transports share
  one request core, and handlers get a per-request context, a catch-all
  method handler and an `extensions` map on capabilities. See
  `mcp-server/CHANGELOG.md` and `mcp-types/CHANGELOG.md` for details and
  migration notes.

## 0.3.0.1 — Package Split

### Changed
- **Breaking**: Split `mcp` into two packages:
  - `mcp-types`: Core protocol types (`MCP.Types`, `MCP.Protocol`, `MCP.Aeson`) with minimal dependencies.
  - `mcp`: Servant-based server (`MCP.Server`) depending on `mcp-types`.
- The `MCP` module has been renamed to `MCP.Server`.
- `MCP.Aeson` is now an exposed module in `mcp-types` (was `other-modules`).

### Migration
1. Change `import MCP` to `import MCP.Server`.
2. If you only need types, depend on `mcp-types` instead of `mcp`.

## 0.1.0.0

### Added
- Initial release.
- JSON-RPC 2.0 protocol layer for MCP (`MCP.Protocol`).
- Core MCP types: resources, tools, prompts, capabilities, and content types (`MCP.Types`).
- MCP server implementation with JWT authentication, request routing, and handler framework (`MCP`).
- Integration test suite covering server lifecycle, authentication, protocol flows, endpoints, and error handling.
