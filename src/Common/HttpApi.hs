-- | THE WIRE-FACING API.
--
-- Mirrors HttpRequest's constructors, but the wire shape per endpoint can
-- differ from the GADT's argument shape arbitrarily. Each field demonstrates
-- a different transformation:
--
--   * GetVideo       → Capture + QueryParam
--   * UpdateProfile  → Capture + record body (args combined)
--   * SearchUsers    → multiple QueryParams (no body)
--   * CreateTodo     → record body (1:1)
--   * StreamLogs     → StreamGet with newline-framed JSON
--
-- This module is only imported by the two dispatcher modules.
module Common.HttpApi where

import Common.Schema
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Servant.API
import Servant.API.Generic

data ApiRoutes mode = ApiRoutes
  { -- Transformation: VideoId → Capture, Maybe Quality → QueryParam.
    -- GADT arg shape was VideoId -> Maybe Quality.
    getVideoR
      :: mode :- "videos"
              :> Capture "id" VideoId
              :> QueryParam "quality" Quality
              :> Get '[JSON] VideoInfo

    -- Transformation: UserId → Capture, (Text, Email) → combined into
    -- UpdateProfilePayload body record.
    -- GADT arg shape was UserId -> Text -> Email.
  , updateProfileR
      :: mode :- "users"
              :> Capture "id" UserId
              :> ReqBody '[JSON] UpdateProfilePayload
              :> Put '[JSON] ()

    -- Transformation: each arg → a query param. Required vs optional via
    -- QueryParam vs QueryParam'.
    -- GADT arg shape was Maybe Text -> Maybe Email -> Int.
  , searchUsersR
      :: mode :- "users" :> "search"
              :> QueryParam "q" Text
              :> QueryParam "email" Email
              :> QueryParam' '[Required, Strict] "limit" Int
              :> Get '[JSON] [User]

    -- Transformation: 1:1 record → body.
    -- GADT arg shape was NewTodo.
  , createTodoR
      :: mode :- "todos"
              :> ReqBody '[JSON] NewTodo
              :> Post '[JSON] TodoId

    -- Transformation: Maybe Severity → optional QueryParam.
    -- Response type SourceIO LogEntry survives StreamGet.
    -- Frames are newline-delimited JSON: each LogEntry on its own line.
  , streamLogsR :: mode :- StreamLogsEndpoint
  } deriving Generic

-- | Flat (non-NamedRoutes) alias for the streaming endpoint, shared with
-- callers that need to derive a client from a single combinator chain
-- (e.g. servant-reflex's 'client', which has no NamedRoutes instance).
type StreamLogsEndpoint =
       "logs" :> "stream"
    :> QueryParam "severity" Severity
    :> StreamGet NewlineFraming JSON (SourceIO LogEntry)

-- | 'StreamLogsEndpoint' under the same Authorization header as the rest
-- of the API. Use this as the API type for 'servant-reflex.client'.
type AuthedStreamLogsApi =
  Header "Authorization" Text :> StreamLogsEndpoint

-- The full API. We wrap everything in an Auth header so all operations
-- require a bearer token. The header is read by the handler wrappers in
-- Server/Auth.hs; for the demo we accept any non-empty token.
data FullApi mode = FullApi
  { authed
      :: mode :- Header "Authorization" Text
              :> NamedRoutes ApiRoutes
  } deriving Generic

fullApi :: Proxy (NamedRoutes FullApi)
fullApi = Proxy
