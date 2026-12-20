{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

{- |
Module:      MCP.Server.HTTP
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Servant-based HTTP transports for the MCP server.

This module provides two HTTP transports:

* 'MCPAPI' / 'mcpAPI' — an authenticated transport using @servant-auth@.
  The auth scheme is configurable via the 'MCPAuth' type family, for which
  the application must provide an instance, e.g.
  @type instance MCPAuth = '[JWT]@ (with 'Servant.Auth.Server.JWT' from
  "Servant.Auth.Server") for JWT bearer tokens.  Use this when your server
  is exposed to the network and you need per-request identity.

* 'SimpleHTTPAPI' / 'simpleHttpApp' — an unauthenticated transport that
  accepts all requests unconditionally.  This should only be used on
  @localhost@ for local development, or behind a reverse proxy (e.g.
  Nginx, Envoy, Cloudflare Access) that handles authentication before
  requests reach the application.  Do __not__ expose it directly to the
  public internet.

Both transports serve the Streamable HTTP transport of two MCP revisions at
the @\/mcp@ endpoint, telling them apart per request: the session-based
@2025-06-18@ (clients start with @initialize@) and the stateless
@2026-07-28@ (every request carries its protocol version and client
capabilities in @_meta@, see "MCP.Server.Modern").  The endpoint is a
Servant 'Raw' route, so the library, not Servant's content negotiation,
decides status, headers and content type of every response; the behaviour
is described in "MCP.Server.HTTP.Internal".  In short: a @POST@ed
@2025-06-18@ request is answered with an SSE stream (@200@,
@text\/event-stream@), a @2026-07-28@ request with a single JSON response
(@application\/json@; @404@ for an unknown method, @400@ for the
revision's validation errors); a notification or response with
@202 Accepted@; a malformed body with @400@ and a JSON-RPC error; any other
method with @405@ and @Allow: POST@.
-}
module MCP.Server.HTTP (
    -- * Authenticated API
    MCPAPI,
    mcpAPI,
    handleMCPRequest,

    -- * Simple (unauthenticated) API
    SimpleHTTPAPI,
    simpleHttpApp,
) where

import Control.Concurrent.MVar
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import MCP.Server.Common
import MCP.Server.HTTP.Internal
import Network.HTTP.Types (methodGet, methodHead, status401, status404)
import Network.Wai qualified as Wai
import Servant
import Servant.Auth.Server (Auth, AuthResult (..))
import Servant.Auth.Server qualified as AuthServer

-- ---------------------------------------------------------------------------
-- Authenticated API
-- ---------------------------------------------------------------------------

{- | Servant API type for the authenticated MCP endpoint.

Authentication via servant-auth, with the scheme determined by the 'MCPAuth'
type family, which the application must instantiate (e.g.
@type instance MCPAuth = '[JWT]@).  Serve it with @serveWithContext@ and a
context that always holds @CookieSettings@ and @JWTSettings@
(servant-auth-server's @Auth@ combinator requires both, and a @ToJWT@
instance for the user type, whatever the scheme), plus whatever else the
chosen schemes' @AuthArgs@ name.

The endpoint is 'Raw': every request to @\/mcp@, whatever its method, is
handled by 'mcpAPI'.  A path below @\/mcp@ is answered with @404@ first;
then a request that fails authentication is answered with @401@ before
anything else is looked at (Origin, method, content type, body).
-}
type MCPAPI =
    "mcp"
        :> Auth MCPAuth MCPHandlerUser
        -- \^ Authentication via servant-auth, scheme chosen by 'MCPAuth'
        :> Raw

-- | Server for 'MCPAPI'.  Same as 'handleMCPRequest'.
mcpAPI :: MVar MCPServerState -> Server MCPAPI
mcpAPI = handleMCPRequest

{- | Handle a request to the authenticated MCP endpoint.

Checks the @servant-auth@ result and answers @401@ when it is not
'AuthServer.Authenticated'; otherwise hands the request to
'mcpHTTPApplication' with the authenticated user.  The @401@ bodies are the
ones earlier versions produced: @{\"error\": \"...\"}@ for @POST@ and other
methods, the plain message for @GET@ and @HEAD@.  The responses are
ordinary WAI responses, so a middleware can add headers such as
@WWW-Authenticate@ to them.
-}
handleMCPRequest ::
    MVar MCPServerState ->
    AuthResult MCPHandlerUser ->
    Tagged Handler Application
handleMCPRequest state_var auth_result = Tagged $ \req send_response ->
    case Wai.pathInfo req of
        -- Paths below /mcp do not exist; answer as Servant did, before auth.
        p | p /= [] && p /= [""] -> send_response $ Wai.responseLBS status404 [] ""
        _ -> case auth_result of
            AuthServer.Authenticated auth_user ->
                mcpHTTPApplication state_var (Just auth_user) req send_response
            AuthServer.NoSuchUser ->
                send_response $ unauthorized req "Invalid authentication credentials"
            AuthServer.BadPassword -> send_response $ unauthorized req "Authentication failed"
            AuthServer.Indefinite -> send_response $ unauthorized req "Authentication error"
  where
    unauthorized :: Wai.Request -> Text -> Wai.Response
    unauthorized req msg = Wai.responseLBS status401 [] (unauthorizedBody req msg)

    unauthorizedBody :: Wai.Request -> Text -> BSL.ByteString
    unauthorizedBody req msg
        | Wai.requestMethod req `elem` [methodGet, methodHead] = BSL.fromStrict (encodeUtf8 msg)
        | otherwise = encode $ object ["error" .= msg]

-- ---------------------------------------------------------------------------
-- Simple (unauthenticated) API
-- ---------------------------------------------------------------------------

{- | Servant API type for the unauthenticated MCP endpoint.

Unlike 'MCPAPI', this does not use @servant-auth@ and performs no
authentication.  See the module documentation for guidance on when it is
safe to use this transport.
-}
type SimpleHTTPAPI = "mcp" :> Raw

{- | Build a WAI 'Application' for the unauthenticated HTTP transport.

Every request is accepted without authentication.  This should only be
used on @localhost@ or behind an authenticating reverse proxy.  No user is
available, so @mcp_handler_init@ is not called.
-}
simpleHttpApp :: MVar MCPServerState -> Application
simpleHttpApp state_var =
    serve (Proxy @SimpleHTTPAPI) $ Tagged $ mcpHTTPApplication state_var Nothing
