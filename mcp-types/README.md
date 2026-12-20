# mcp-types — MCP protocol types for Haskell

[![mcp-types on Hackage](https://img.shields.io/hackage/v/mcp-types.svg)](https://hackage.haskell.org/package/mcp-types)

Core type definitions and JSON-RPC protocol layer for the
[Model Context Protocol (MCP)](https://modelcontextprotocol.io/).

This package contains only the pure protocol types with minimal dependencies,
making it suitable for building both clients and servers on any framework.
It implements MCP protocol revision **2025-06-18** and the additions of the
stateless revision **2026-07-28** listed below.
For a ready-made Servant-based server, see the
[`mcp`](https://hackage.haskell.org/package/mcp) package.

## Modules

- **`MCP.Types`** — Core MCP data types: Content, Resource, Tool, Prompt,
  Capability, Implementation, and more.
- **`MCP.Protocol`** — JSON-RPC 2.0 message wrappers, all client/server
  request/response types, notification types, and protocol constants.
  Re-exports the [`jsonrpc`](https://hackage.haskell.org/package/jsonrpc)
  transport types.
- **`MCP.Aeson`** — Custom Aeson parsing options used internally.

## Install

```cabal
build-depends:
    base
  , aeson
  , mcp-types
```

## MCP Protocol Support

| Operation | Description |
|-----------|-------------|
| `initialize` | Start session and negotiate capabilities (`2025-06-18`) |
| `server/discover` | Result type `DiscoverResult` (`2026-07-28`) |
| `ping` | Health check |
| `resources/list` | List available resources |
| `resources/templates/list` | List resource templates |
| `resources/read` | Read resource contents |
| `resources/subscribe` | Subscribe to resource updates |
| `resources/unsubscribe` | Unsubscribe from resource updates |
| `prompts/list` | List available prompts |
| `prompts/get` | Get prompt with arguments |
| `tools/list` | List available tools |
| `tools/call` | Execute a tool |
| `completion/complete` | Auto-completion with context |
| `logging/setLevel` | Set logging level |
| `sampling/createMessage` | Request LLM sampling |
| `roots/list` | List client root directories |
| `elicitation/create` | Request user input via forms |

`ServerCapabilities` and `ClientCapabilities` carry an optional `extensions`
map (MCP revision `2026-07-28`) keyed by extension identifier, e.g.
`"io.modelcontextprotocol/tasks"`. `ClientCapabilities` decodes the
capabilities of clients of revisions `2025-06-18`, `2025-11-25` and
`2026-07-28`; members it does not model are ignored.

For revision `2026-07-28` the package also has:

- `DiscoverResult`, the answer to `server/discover` (`supportedVersions`,
  `capabilities`, `instructions`, `resultType`, `ttlMs`, `cacheScope`,
  `_meta`), and `CacheScope` (`"public"` / `"private"`);
- version constants: `pROTOCOL_VERSION` (`2025-06-18`, unchanged),
  `mODERN_PROTOCOL_VERSION` (`2026-07-28`), `sUPPORTED_MODERN_PROTOCOL_VERSIONS`
  (`["2026-07-28"]`), `sUPPORTED_LEGACY_PROTOCOL_VERSIONS` (`["2025-06-18"]`,
  what `initialize` negotiates) and `sUPPORTED_PROTOCOL_VERSIONS` (both, the
  modern one first, as `server/discover` reports them);
- error codes `hEADER_MISMATCH` (-32020), `mISSING_REQUIRED_CLIENT_CAPABILITY`
  (-32021) and `uNSUPPORTED_PROTOCOL_VERSION` (-32022), and
  `rESOURCE_NOT_FOUND` (-32002, the legacy code for a missing resource);
- the reserved `_meta` keys (`mETA_PROTOCOL_VERSION`,
  `mETA_CLIENT_CAPABILITIES`, `mETA_SERVER_INFO`, ...).

Request and result types of `2026-07-28` beyond these (for example
`InputRequiredResult` or `subscriptions/listen`) are not modelled yet.

## License

MPL-2.0
