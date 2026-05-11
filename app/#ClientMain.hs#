-- | Exercises every endpoint via the GADT dispatcher.
--
-- The streaming endpoint's output should appear ONE LINE AT A TIME over
-- ~5 seconds, demonstrating that bytes flow as the server produces them
-- rather than after the response is buffered.
module Main where

import Client.Dispatch
import Common.HttpRequest
import Common.Schema
import qualified Data.Text as T
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Servant.Client.Streaming (BaseUrl (..), Scheme (..), mkClientEnv)
import qualified Servant.Types.SourceT as S

main :: IO ()
main = do
  manager <- newManager defaultManagerSettings
  let env   = mkClientEnv manager (BaseUrl Http "localhost" 8080 "")
      token = "Bearer demo-token-alice"

  putStrLn "═══════════════ GADT → Servant demo ═══════════════"
  putStrLn ""

  -- 1. GetVideo (Capture + QueryParam)
  putStrLn "── GetVideo 42 (Just HD) ──"
  putStrLn "   GADT: GetVideo (VideoId 42) (Just HD)"
  putStrLn "   Wire: GET /videos/42?quality=HD"
  withHttpRequest env token (GetVideo (VideoId 42) (Just HD)) print
  putStrLn ""

  -- 2. UpdateProfile (Capture + repacked body record)
  putStrLn "── UpdateProfile (split args → body record) ──"
  putStrLn "   GADT: UpdateProfile (UserId 1) \"Alice Smith\" (Email \"alice@new.com\")"
  putStrLn "   Wire: PUT /users/1  body={\"_upp_name\":\"Alice Smith\",\"_upp_email\":\"alice@new.com\"}"
  withHttpRequest env token
    (UpdateProfile (UserId 1) "Alice Smith" (Email "alice@new.com"))
    print
  putStrLn ""

  -- 3. SearchUsers (multiple QueryParams)
  putStrLn "── SearchUsers ──"
  putStrLn "   GADT: SearchUsers (Just \"al\") Nothing 5"
  putStrLn "   Wire: GET /users/search?q=al&limit=5"
  withHttpRequest env token (SearchUsers (Just "al") Nothing 5) print
  putStrLn ""

  -- 4. CreateTodo (1:1 record body)
  putStrLn "── CreateTodo (1:1) ──"
  putStrLn "   GADT: CreateTodo (NewTodo \"call jenga\" \"...\")"
  putStrLn "   Wire: POST /todos  body=NewTodo JSON"
  withHttpRequest env token
    (CreateTodo (NewTodo "call jenga" "ask about cookie auth"))
    print
  putStrLn ""

  -- 5. StreamLogs (streaming response)
  putStrLn "── StreamLogs (streaming — watch the timing) ──"
  putStrLn "   GADT: StreamLogs (Just Warn)"
  putStrLn "   Wire: GET /logs/stream?severity=Warn   newline-framed JSON"
  putStrLn "   Expected: 10 entries, one every 500ms."
  putStrLn "   Each line below printed as it arrives over the wire:"
  putStrLn ""

  withHttpRequest env token (StreamLogs (Just Warn)) $ \case
    Left err -> putStrLn $ "  stream failed: " <> show err
    Right (S.SourceT k) -> k drain

  putStrLn ""
  putStrLn "═══════════════ done ═══════════════"
  where
    drain :: S.StepT IO LogEntry -> IO ()
    drain = \case
      S.Stop          -> putStrLn "  (stream closed)"
      S.Error e       -> putStrLn $ "  stream error: " <> e
      S.Skip s        -> drain s
      S.Effect ms     -> ms >>= drain
      S.Yield entry s -> do
        putStrLn $ "  ← " <> show (_logEntry_time entry)
                <> " [" <> show (_logEntry_severity entry) <> "] "
                <> T.unpack (_logEntry_message entry)
        drain s
