{-# LANGUAGE TypeFamilies #-}
-- | THE CLIENT DISPATCHER.
--
-- Translates an application-level 'HttpRequest' GADT value into a servant
-- 'ClientM' call. This is the mirror image of 'Server.Dispatch':
--
--   * The server unpacks wire shapes into handler args.
--   * The client packs GADT args into wire shapes.
--
-- Watch 'UpdateProfile' below: the GADT has three loose args
-- @(UserId, Text, Email)@, but the wire expects @(UserId, UpdateProfilePayload)@.
-- The dispatcher repackages.
--
-- We use 'Servant.Client.Streaming' throughout so that the streaming
-- endpoint and the regular endpoints can share one dispatcher.
module Client.Dispatch where

import Common.HttpApi
import Common.HttpRequest
import Common.Schema
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Servant.API
import Servant.Client.Streaming (ClientEnv, ClientError, ClientM, client, withClientM)
import Servant.Client.Generic (AsClientT)

-- The full client. Pattern-matched at the top so each field is a
-- standalone callable function.
fullClient :: FullApi (AsClientT ClientM)
fullClient = client (Proxy @(NamedRoutes FullApi))

-- Pass the bearer token once; get a record of authenticated client
-- functions back. (Mirrors how the server's @authed@ field takes the
-- auth header and yields the inner ApiRoutes record.)
withToken :: Text -> ApiRoutes (AsClientT ClientM)
withToken token = authed fullClient (Just token)

-- | The GADT → ClientM dispatch.
--
-- For each constructor we translate the GADT's args into the wire-arg
-- shape (the inverse of what Server.Dispatch does on the way in).
dispatchHttpRequest :: Text -> HttpRequest a -> ClientM a
dispatchHttpRequest token = \case
  -- 1:1 pass-through:
  GetVideo vid mQuality ->
    getVideoR (withToken token) vid mQuality

  -- Pack 3 GADT args → wire's (id, UpdateProfilePayload):
  UpdateProfile uid name email ->
    updateProfileR (withToken token) uid
      (UpdateProfilePayload name email)

  SearchUsers mQ mEmail limit ->
    searchUsersR (withToken token) mQ mEmail limit

  CreateTodo newTodo ->
    createTodoR (withToken token) newTodo

  StreamLogs mSev ->
    streamLogsR (withToken token) mSev

-- | Single entry point for both streaming and non-streaming operations.
--
-- 'withClientM' scopes the HTTP connection's lifetime to the callback,
-- which is essential for streaming endpoints (where chunks arrive over
-- time) and harmless for non-streaming ones.
withHttpRequest
  :: ClientEnv
  -> Text
  -> HttpRequest a
  -> (Either ClientError a -> IO r)
  -> IO r
withHttpRequest env token req k =
  withClientM (dispatchHttpRequest token req) env k
