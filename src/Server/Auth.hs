-- | Bearer token auth wrapper.
--
-- Servant's Header combinator gives us @Maybe Text@ at each handler. The
-- 'withAuth' helper takes that and a "post-auth" action expecting a 'User',
-- runs it if the token is valid, otherwise throws HTTP 401.
--
-- Handlers in Server.Handlers receive the validated 'User' as their first
-- argument — they never see the raw token. Same pattern as ace-ws's
-- @withConstrainedPrivateJSONRequestResponse@ where handlers receive a
-- validated @Id Account@.
module Server.Auth where

import Common.Schema
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Servant (Handler, err401, errBody, throwError)

-- For the demo: a hardcoded token → User mapping. In real code: read the
-- cookie/JWT/whatever, look up the principal in your DB.
tokenDb :: Map.Map Text User
tokenDb = Map.fromList
  [ ("Bearer demo-token-alice",
      User (UserId 1) "alice" (Email "alice@example.com"))
  , ("Bearer demo-token-bob",
      User (UserId 2) "bob"   (Email "bob@example.com"))
  ]

-- | Higher-order auth gate. Takes the raw Authorization header from
-- servant; runs the action with a validated 'User', or 401s.
withAuth :: Maybe Text -> (User -> Handler a) -> Handler a
withAuth Nothing _ =
  throwError err401 { errBody = "missing Authorization header" }
withAuth (Just tok) action =
  case Map.lookup (T.strip tok) tokenDb of
    Just user -> action user
    Nothing   -> throwError err401 { errBody = "invalid bearer token" }
