-- | THE BUSINESS LOGIC.
--
-- Plain handler functions taking @User -> args -> Handler result@. No servant
-- imports, no awareness of HTTP details. By the time these run, the auth
-- wrapper has already validated the token.
module Server.Handlers where

import Common.Schema
import qualified Common.HttpRequest as App  -- only for type aliases
import Control.Concurrent (threadDelay)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Servant (Handler)
import qualified Servant.Types.SourceT as S

-- ── GetVideo ──────────────────────────────────────────────────
-- The handler signature matches the GADT constructor's args + the auth
-- principal: VideoId -> Maybe Quality (from the GADT)
-- + User (from auth) → response.
getVideoHandler :: User -> VideoId -> Maybe Quality -> Handler VideoInfo
getVideoHandler user vid mQuality = liftIO $ do
  putStrLn $ "[server] " <> show (_user_name user)
          <> " fetched video " <> show vid
  pure VideoInfo
    { _videoInfo_id      = vid
    , _videoInfo_title   = "Demo Video #" <> T.pack (show (unVideoId vid))
    , _videoInfo_quality = maybe HD id mQuality
    , _videoInfo_url     = "https://example.com/videos/"
                        <> T.pack (show (unVideoId vid)) <> ".mp4"
    }

-- ── UpdateProfile ────────────────────────────────────────────
-- The handler signature mirrors the GADT's args (UserId, Text, Email),
-- NOT the wire's record body. The dispatcher unpacks UpdateProfilePayload
-- on the way in.
updateProfileHandler :: User -> UserId -> Text -> Email -> Handler ()
updateProfileHandler caller targetId newName newEmail = liftIO $ do
  putStrLn $ "[server] " <> show (_user_name caller)
          <> " updated profile " <> show targetId
          <> " name=" <> T.unpack newName
          <> " email=" <> T.unpack (unEmail newEmail)
  pure ()

-- ── SearchUsers ──────────────────────────────────────────────
searchUsersHandler :: User -> Maybe Text -> Maybe Email -> Int -> Handler [User]
searchUsersHandler _user mQ mEmail limit = liftIO $ do
  putStrLn $ "[server] search q=" <> show mQ
          <> " email=" <> show mEmail
          <> " limit=" <> show limit
  -- Return a few synthetic users matching the filter shape:
  pure $ take limit
    [ User (UserId 1) "alice" (Email "alice@example.com")
    , User (UserId 2) "bob"   (Email "bob@example.com")
    , User (UserId 3) "carol" (Email "carol@example.com")
    ]

-- ── CreateTodo ───────────────────────────────────────────────
createTodoHandler :: User -> NewTodo -> Handler TodoId
createTodoHandler user nt = liftIO $ do
  putStrLn $ "[server] " <> show (_user_name user)
          <> " created todo: " <> T.unpack (_newTodo_title nt)
  pure (TodoId 42)  -- in real code, return the inserted row's id

-- ── StreamLogs ───────────────────────────────────────────────
-- Returns a SourceIO that yields LogEntries over time. The Stream router
-- in servant-server walks this, framing each frame as newline-delimited
-- JSON and flushing per yield.
streamLogsHandler :: User -> Maybe Severity -> Handler (App.SourceIO LogEntry)
streamLogsHandler user mSev = liftIO $ do
  putStrLn $ "[server] " <> show (_user_name user)
          <> " subscribed to logs, severity=" <> show mSev
  pure (logSource mSev 10)
  where
    -- Yields 'n' synthetic log entries with 500ms between each.
    logSource :: Maybe Severity -> Int -> App.SourceIO LogEntry
    logSource severity n = S.SourceT $ \k -> k (loop n 0)
      where
        loop remaining idx
          | remaining <= 0 = S.Stop
          | otherwise      = S.Effect $ do
              threadDelay 500_000
              now <- getCurrentTime
              let entry = LogEntry
                    { _logEntry_time     = now
                    , _logEntry_severity = maybe Info id severity
                    , _logEntry_message  = "demo log #" <> T.pack (show idx)
                    }
              pure (S.Yield entry (loop (remaining - 1) (idx + 1)))
