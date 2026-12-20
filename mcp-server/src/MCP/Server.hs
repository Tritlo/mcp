{- |
Module:      MCP.Server
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Model Context Protocol (MCP) server implementation.

This module re-exports everything from the transport-specific modules
for backwards compatibility.  For finer-grained imports use:

* "MCP.Server.Common"     — types, state, request routing, tool helpers
* "MCP.Server.HTTP"       — HTTP transports (authenticated via 'MCPAuth', and unauthenticated)
* "MCP.Server.Stdio"      — stdio transport

Both transports serve the session-based revision @2025-06-18@ and the
stateless @2026-07-28@ side by side.  The machinery of the latter lives in
"MCP.Server.Modern", an internal interface that this module does not
re-export and that may change without notice; applications do not need it.
-}
module MCP.Server (
    module MCP.Server.Common,
    module MCP.Server.HTTP,
    module MCP.Server.Stdio,
) where

import MCP.Server.Common
import MCP.Server.HTTP
import MCP.Server.Stdio
