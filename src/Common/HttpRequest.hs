-- | THE APPLICATION-FACING API.
--
-- This GADT is what calling code (server-side business logic and client-side
-- callers) speaks. Each constructor is one operation.
--
-- Notice how the GADT shape is *domain-shaped*: it carries the values the
-- application reasons about (VideoId, Quality, Text fields, etc.) without
-- caring how they'll be encoded on the wire. The wire encoding is decided
-- separately in 'Common.HttpApi' and 'Client.Dispatch' / 'Server.Dispatch'.
module Common.HttpRequest where

import Common.Schema
import Data.Text (Text)
import Servant.Types.SourceT (SourceT)

-- | Library that's neutral to its monad (works with both servant-server's
-- 'Handler' and servant-client's 'ClientM').
type SourceIO = SourceT IO

data HttpRequest a where

  -- Simple wire shape: id → URL capture, optional quality → query param.
  -- Wire: GET /videos/42?quality=HD
  GetVideo
    :: VideoId
    -> Maybe Quality
    -> HttpRequest VideoInfo

  -- Split shape: id → URL capture, two args → combined body record.
  -- Wire: PUT /users/42  body: {"name":"alice","email":"a@example.com"}
  UpdateProfile
    :: UserId
    -> Text                     -- name
    -> Email
    -> HttpRequest ()

  -- All-query-params shape.
  -- Wire: GET /users/search?q=alice&email=...&limit=20
  SearchUsers
    :: Maybe Text               -- name fragment
    -> Maybe Email              -- exact email
    -> Int                      -- limit (required)
    -> HttpRequest [User]

  -- Boring 1:1 shape: record → body, returns id.
  -- Wire: POST /todos  body: NewTodo JSON
  CreateTodo
    :: NewTodo
    -> HttpRequest TodoId

  -- Streaming response.
  -- Wire: GET /logs/stream?severity=Warn  → newline-framed JSON, one entry
  -- per server-side flush.
  StreamLogs
    :: Maybe Severity
    -> HttpRequest (SourceIO LogEntry)

deriving stock instance Show (HttpRequest a)
