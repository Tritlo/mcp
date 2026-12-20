{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module:      MCP.Server.Stdio
License:     MPL-2.0
Maintainer:  <matti@dpella.io>, <lobo@dpella.io>

Stdio transport for the MCP server.

Reads JSON-RPC messages line-by-line from an input handle and writes
responses to an output handle. This transport performs no authentication
(it does not use 'MCPAuth' or @servant-auth@); it is assumed that the
process boundary provides authentication.
-}
module MCP.Server.Stdio (
    serveStdio,
) where

import Control.Monad.Except
import Control.Monad.State.Lazy
import Data.Aeson (encode)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.IORef
import Data.Text qualified as T
import MCP.Server.Common
import System.IO (BufferMode (..), Handle, hFlush, hIsEOF, hSetBuffering)

{- | Run the MCP server over stdio transport.

Reads JSON-RPC messages line-by-line from the input handle,
processes them through the standard MCP message handler, and writes
JSON-RPC responses line-by-line to the output handle.

Stdio transport performs no authentication (no 'MCPAuth' \/
@servant-auth@); it is assumed that the process boundary provides
authentication.

The server runs until EOF is reached on the input handle.

One process serves one client, so the lifecycle is enforced: until the
client has sent @initialize@, every request but @ping@ and @initialize@ is
answered with @-32002@ (see 'processMethod').

Handlers can read the request context with 'getRequestContext': after
@initialize@ it holds the protocol version the server answered with and the
client capabilities the client sent (typed and raw); it has no HTTP headers.
'getCurrentUser' is not touched by this transport.

__Note:__ When a handler returns 'ProcessClientInput', the server writes a
request to the client and blocks on the input handle until a response
arrives.  There is no timeout — if the client never responds, the server
will block indefinitely.
-}
serveStdio ::
    -- | Input handle (typically stdin)
    Handle ->
    -- | Output handle (typically stdout)
    Handle ->
    -- | Initial server state
    MCPServerState ->
    IO ()
serveStdio h_in h_out initial_state = do
    hSetBuffering h_in LineBuffering
    hSetBuffering h_out LineBuffering
    state_ref <- newIORef initial_state
    -- What this client's initialize established, for the request context.
    -- Kept here rather than in MCPServerState: it is specific to this
    -- transport's one-client-per-process session.
    session_ref <- newIORef legacyRequestContext
    loop session_ref state_ref
  where
    loop :: IORef RequestContext -> IORef MCPServerState -> IO ()
    loop session_ref state_ref = do
        eof <- hIsEOF h_in
        if eof
            then return ()
            else do
                line <- BS.hGetLine h_in
                case Aeson.eitherDecodeStrict' line of
                    Left err -> do
                        -- JSON parse error — write error response with null id
                        writeMsg $
                            ErrorMessage $
                                JSONRPCError rPC_VERSION (RequestId Aeson.Null) $
                                    JSONRPCErrorInfo pARSE_ERROR (T.pack err) Nothing
                        loop session_ref state_ref
                    Right msg -> do
                        processStdioMessage session_ref state_ref msg
                        loop session_ref state_ref

    processStdioMessage :: IORef RequestContext -> IORef MCPServerState -> JSONRPCMessage -> IO ()
    processStdioMessage session_ref state_ref = \case
        NotificationMessage _ ->
            -- Notifications don't produce a response
            return ()
        ErrorMessage _ ->
            -- Client sent an error — nothing to respond to
            return ()
        ResponseMessage _ ->
            -- Unexpected response from client outside of ProcessClientInput
            return ()
        RequestMessage (JSONRPCRequest jsonrpc req_id method params) -> do
            -- Validate JSON-RPC version
            if jsonrpc /= rPC_VERSION
                then
                    writeMsg $
                        ErrorMessage $
                            JSONRPCError rPC_VERSION req_id $
                                JSONRPCErrorInfo iNVALID_REQUEST "Invalid jsonrpc version" Nothing
                else do
                    -- Validate request ID
                    if not (isValidRequestId req_id)
                        then
                            writeMsg $
                                ErrorMessage $
                                    JSONRPCError rPC_VERSION req_id $
                                        JSONRPCErrorInfo iNVALID_REQUEST "Invalid request ID" Nothing
                        else do
                            cur_st <- readIORef state_ref
                            let initialized = mcp_server_initialized cur_st
                            ctx <- readIORef session_ref

                            -- Process the request with its context set
                            -- (cleared again by withRequestContext)
                            (res, new_st) <-
                                flip runStateT cur_st $
                                    withRequestContext ctx $
                                        processMethod initialized method params
                            writeIORef state_ref new_st

                            -- A successful initialize sets the context of
                            -- every later request.
                            case (method, res) of
                                ("initialize", ProcessSuccess init_result) ->
                                    writeIORef session_ref (initializedContext params init_result)
                                _ -> return ()

                            -- Handle ProcessClientInput by synchronous read/write
                            resolved <- resolveClientInput ctx state_ref res

                            -- Convert result to response message
                            case resolved of
                                Left err_info ->
                                    writeMsg $ ErrorMessage $ JSONRPCError rPC_VERSION req_id err_info
                                Right final_res -> writeResult req_id final_res

                            -- Finalize handler state
                            st <- readIORef state_ref
                            case mcp_handler_finalize st of
                                Nothing -> return ()
                                Just finalizer -> do
                                    h_st' <- finalizer (mcp_handler_state st)
                                    writeIORef state_ref st{mcp_handler_state = h_st'}

    -- | Write the final result of a request.
    writeResult :: RequestId -> ProcessResult Aeson.Value -> IO ()
    writeResult req_id = \case
        ProcessServerError err ->
            writeMsg $
                ErrorMessage $
                    JSONRPCError rPC_VERSION req_id $
                        JSONRPCErrorInfo iNTERNAL_ERROR err Nothing
        ProcessRPCError rpc_code rpc_msg ->
            writeMsg $
                ErrorMessage $
                    JSONRPCError rPC_VERSION req_id $
                        JSONRPCErrorInfo rpc_code rpc_msg Nothing
        ProcessSuccess response ->
            writeMsg $
                ResponseMessage $
                    JSONRPCResponse rPC_VERSION req_id (recurReplaceMeta response)
        ProcessClientInput{} ->
            -- Should not happen after resolveClientInput
            writeMsg $
                ErrorMessage $
                    JSONRPCError rPC_VERSION req_id $
                        JSONRPCErrorInfo iNTERNAL_ERROR "Unresolved client input" Nothing

    -- \| Resolve ProcessClientInput by writing a request to the client and
    -- reading the response synchronously from stdin.
    --
    -- A client error answer ends the request with 'clientInputErrorInfo'
    -- (@Left@), as on the HTTP transports.  Every continuation runs with the
    -- original request's context.
    resolveClientInput ::
        RequestContext ->
        IORef MCPServerState ->
        ProcessResult Aeson.Value ->
        IO (Either JSONRPCErrorInfo (ProcessResult Aeson.Value))
    resolveClientInput ctx state_ref = \case
        ProcessClientInput ci_mthd ci_params ci_cont -> do
            -- Draw a request ID (see 'newServerRequestId')
            r_id <- newServerRequestId . mcp_pending_responses =<< readIORef state_ref

            -- Write the server-to-client request
            writeMsg $
                RequestMessage $
                    JSONRPCRequest rPC_VERSION (RequestId $ Aeson.Number $ fromIntegral r_id) ci_mthd ci_params

            -- Read the client's response synchronously
            resp_line <- BS.hGetLine h_in
            case Aeson.eitherDecodeStrict' @JSONRPCMessage resp_line of
                Right (ResponseMessage (JSONRPCResponse _ _ result)) -> do
                    -- Run the continuation with the client's response
                    cur_st <- readIORef state_ref
                    (cont_result, new_st) <-
                        runStateT (withRequestContext ctx (runExceptT $ ci_cont result)) cur_st
                    writeIORef state_ref new_st
                    case cont_result of
                        Left err -> return $ Right $ ProcessServerError err
                        Right next_res -> resolveClientInput ctx state_ref next_res
                Right (ErrorMessage (JSONRPCError _ _ err_info)) ->
                    return $ Left $ clientInputErrorInfo ci_mthd err_info
                _ ->
                    return $ Right $ ProcessServerError "Expected response to client input request"
        other -> return (Right other)

    writeMsg :: JSONRPCMessage -> IO ()
    writeMsg msg = do
        BSL.hPut h_out (encode msg)
        BSL.hPut h_out "\n"
        hFlush h_out

{- | The context of the requests that follow a successful @initialize@ on
the stdio transport: one process serves one client, so the protocol version
the server answered with and the client capabilities the client sent (typed
and raw) hold for every later request.  Before @initialize@ (and for the
@initialize@ request itself) they are not known.
-}
initializedContext ::
    -- | The params of the @initialize@ request
    Aeson.Value ->
    -- | Its result
    Aeson.Value ->
    RequestContext
initializedContext params result =
    legacyRequestContext
        { request_protocol_version = member "protocolVersion" result >>= parseMaybe
        , request_client_capabilities = raw_caps >>= parseMaybe
        , request_client_capabilities_raw = raw_caps
        }
  where
    raw_caps = member "capabilities" params
    member k (Aeson.Object o) = KM.lookup k o
    member _ _ = Nothing
    parseMaybe :: (Aeson.FromJSON a) => Aeson.Value -> Maybe a
    parseMaybe v = case Aeson.fromJSON v of
        Aeson.Success a -> Just a
        Aeson.Error _ -> Nothing
