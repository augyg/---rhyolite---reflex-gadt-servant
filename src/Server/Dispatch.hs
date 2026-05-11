{-# LANGUAGE FlexibleContexts #-}
-- | THE BACKEND DISPATCHER.
--
-- Builds the servant 'Server' by composing 'withAuth' + the existing
-- handler functions. Each field of 'ApiRoutes' translates the wire-arg
-- shape into the handler-arg shape.
--
-- Watch 'updateProfileR' below: the wire delivers
-- @(UserId, UpdateProfilePayload)@, but the handler wants
-- @(UserId, Text, Email)@. The dispatcher does the unpacking on the way in.
--
-- This is the only file where servant's API + the auth wrapper + the
-- plain handler functions all meet.
module Server.Dispatch where

import Common.HttpApi
import Common.Schema
import Server.Auth (withAuth)
import Server.Handlers
import Servant (Handler)
import Servant.Server.Generic (AsServerT)

fullServer :: FullApi (AsServerT Handler)
fullServer = FullApi
  { authed = \mAuthHeader -> ApiRoutes

      ------------------------------------------------------------
      -- GetVideo: wire args (VideoId, Maybe Quality) match the
      -- handler args 1:1. Just thread the auth user in.
      ------------------------------------------------------------
      { getVideoR = \vid mQuality ->
          withAuth mAuthHeader $ \user ->
            getVideoHandler user vid mQuality

      ------------------------------------------------------------
      -- UpdateProfile: wire delivers (UserId, UpdateProfilePayload)
      -- but the handler wants (UserId, Text, Email). Unpack the
      -- payload record here so the handler stays "domain-shaped."
      ------------------------------------------------------------
      , updateProfileR = \uid (UpdateProfilePayload name email) ->
          withAuth mAuthHeader $ \user ->
            updateProfileHandler user uid name email

      ------------------------------------------------------------
      -- SearchUsers: wire and handler args match 1:1.
      ------------------------------------------------------------
      , searchUsersR = \mQ mEmail limit ->
          withAuth mAuthHeader $ \user ->
            searchUsersHandler user mQ mEmail limit

      ------------------------------------------------------------
      -- CreateTodo: 1:1.
      ------------------------------------------------------------
      , createTodoR = \newTodo ->
          withAuth mAuthHeader $ \user ->
            createTodoHandler user newTodo

      ------------------------------------------------------------
      -- StreamLogs: 1:1. The SourceIO LogEntry survives through
      -- servant's stream router automatically.
      ------------------------------------------------------------
      , streamLogsR = \mSev ->
          withAuth mAuthHeader $ \user ->
            streamLogsHandler user mSev
      }
  }
-- Per-endpoint pattern:
--   withAuth mAuthHeader $ \user -> <handler> user <wire-to-handler args>
--
-- For 1:1 args, just pass them through. For shape transformations
-- (like UpdateProfile), do the destructuring/repackaging in the lambda.
