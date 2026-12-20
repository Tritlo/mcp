# Changelog

## 0.2.0.0

### Added
- Types of MCP revision `2026-07-28`: `DiscoverResult` (the answer to
  `server/discover`: `supportedVersions`, `capabilities`, `instructions`,
  `resultType`, `ttlMs`, `cacheScope`, `_meta`) and `CacheScope`
  (`CachePublic` / `CachePrivate`, encoded as `"public"` / `"private"`).
- Constants in `MCP.Protocol`: `mODERN_PROTOCOL_VERSION` (`"2026-07-28"`),
  `sUPPORTED_MODERN_PROTOCOL_VERSIONS` (`["2026-07-28"]`),
  `sUPPORTED_LEGACY_PROTOCOL_VERSIONS` (`["2025-06-18"]`, what `initialize`
  negotiates), `sUPPORTED_PROTOCOL_VERSIONS` (both, the modern one first),
  the error codes `hEADER_MISMATCH` (-32020),
  `mISSING_REQUIRED_CLIENT_CAPABILITY` (-32021),
  `uNSUPPORTED_PROTOCOL_VERSION` (-32022) and `rESOURCE_NOT_FOUND` (-32002,
  the legacy code for a missing resource), and the reserved `_meta` keys
  (`mETA_PROTOCOL_VERSION`, `mETA_CLIENT_CAPABILITIES`, `mETA_CLIENT_INFO`,
  `mETA_LOG_LEVEL`, `mETA_SERVER_INFO`, `mETA_SUBSCRIPTION_ID`).
  `pROTOCOL_VERSION` keeps its value, `"2025-06-18"`.
- `extensions :: Maybe (Map Text Value)` on `ServerCapabilities` and
  `ClientCapabilities`: the MCP extensions (revision `2026-07-28`) a server
  or client supports, keyed by extension identifier (for example
  `"io.modelcontextprotocol/tasks"`), each mapped to its settings object (the
  schema requires an object; the field accepts any JSON value, so
  applications should supply objects). It
  is omitted from the JSON when `Nothing`, so values that do not set it
  encode exactly as before. Decoding is tolerant: an `extensions` member
  that is not a JSON object (an array, string, number, boolean or `null`)
  decodes as `Nothing`, as it did when the member was an unknown key, so
  `initialize` from such a client does not start failing with `-32602`.

### Changed
- The new exports can clash with names in modules that import `MCP.Types`
  or `MCP.Protocol` unqualified and without an import list (for example a
  local `ttlMs`, `cacheScope` or `resultType` is now ambiguous or, under
  `-Wall`, shadows a record field). JSON of existing types is unchanged.
- **Breaking**: both records have one more field. Record construction with
  field names needs `extensions = Nothing`; a missing field is only a
  warning (`-Wmissing-fields`, an error under `-Werror`), and the value then
  throws when it is encoded, because encoding reads every field (for a
  server, every `initialize` and `server/discover` result). Positional
  construction
  (`ServerCapabilities a b c d e f`) needs one more argument.
- `ClientCapabilities` is documented and tested to decode the capabilities of
  clients of revisions `2025-06-18`, `2025-11-25` and `2026-07-28`, including
  `sampling: {context, tools}`, `elicitation: {form, url}`, `tasks` and
  unknown members. The members `SamplingCapability` and
  `ElicitationCapability` do not model are accepted and ignored, as before.

## 0.1.1

### Added
- `sERVER_NOT_INITIALIZED` error code constant (-32002) in `MCP.Protocol`.

## 0.1.0

### Added
- Initial release, split from the `mcp` package.
- `MCP.Types`: Core MCP data types (Content, Resource, Tool, Prompt, Capability, etc.)
- `MCP.Protocol`: JSON-RPC 2.0 message wrappers and all client/server request/response types.
- `MCP.Aeson`: Custom Aeson parsing options.

### Fixed
- Make `params` optional in `JSONRPCRequest`, `JSONRPCNotification`,
  `ViaJSONRPCRequest`, and `ViaJSONRPCNotification` `FromJSON` instances.
  JSON-RPC 2.0 allows omitting the `params` field; previously a missing
  `params` caused requests to be silently misparsed as notifications
  (losing the `id` and never receiving a response).
