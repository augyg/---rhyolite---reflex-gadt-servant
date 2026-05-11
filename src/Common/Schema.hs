-- | Domain types shared by server and client.
module Common.Schema where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))

-- IDs
newtype VideoId = VideoId { unVideoId :: Int64 }
  deriving stock (Generic, Show, Eq, Ord)
  deriving newtype (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

newtype UserId = UserId { unUserId :: Int64 }
  deriving stock (Generic, Show, Eq, Ord)
  deriving newtype (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

newtype TodoId = TodoId { unTodoId :: Int64 }
  deriving stock (Generic, Show, Eq, Ord)
  deriving newtype (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

newtype Email = Email { unEmail :: Text }
  deriving stock (Generic, Show, Eq, Ord)
  deriving newtype (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

-- Plain enums
data Quality = SD | HD | UHD
  deriving stock (Generic, Show, Eq, Read, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON)

instance FromHttpApiData Quality where parseUrlPiece = parseBoundedTextData
instance ToHttpApiData   Quality where toUrlPiece    = textShow

data Severity = Debug | Info | Warn | ErrorSev
  deriving stock (Generic, Show, Eq, Read, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON)

instance FromHttpApiData Severity where parseUrlPiece = parseBoundedTextData
instance ToHttpApiData   Severity where toUrlPiece    = textShow

-- Domain records
data VideoInfo = VideoInfo
  { _videoInfo_id      :: VideoId
  , _videoInfo_title   :: Text
  , _videoInfo_quality :: Quality
  , _videoInfo_url     :: Text
  } deriving stock (Generic, Show, Eq)
    deriving anyclass (FromJSON, ToJSON)

data User = User
  { _user_id    :: UserId
  , _user_name  :: Text
  , _user_email :: Email
  } deriving stock (Generic, Show, Eq)
    deriving anyclass (FromJSON, ToJSON)

data NewTodo = NewTodo
  { _newTodo_title :: Text
  , _newTodo_body  :: Text
  } deriving stock (Generic, Show, Eq)
    deriving anyclass (FromJSON, ToJSON)

data LogEntry = LogEntry
  { _logEntry_time     :: UTCTime
  , _logEntry_severity :: Severity
  , _logEntry_message  :: Text
  } deriving stock (Generic, Show, Eq)
    deriving anyclass (FromJSON, ToJSON)

-- A wire-only payload type used by UpdateProfile. Application code never
-- constructs this directly — the dispatcher repackages GADT args into it.
data UpdateProfilePayload = UpdateProfilePayload
  { _upp_name  :: Text
  , _upp_email :: Email
  } deriving stock (Generic, Show, Eq)
    deriving anyclass (FromJSON, ToJSON)

-- Helpers
textShow :: Show a => a -> Text
textShow = T.pack . show

parseBoundedTextData :: forall a. (Bounded a, Enum a, Show a) => Text -> Either Text a
parseBoundedTextData t =
  case lookup t [(textShow x, x) | x <- [minBound .. maxBound :: a]] of
    Just x  -> Right x
    Nothing -> Left ("invalid value: " <> t)
