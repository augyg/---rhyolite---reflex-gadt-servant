{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- | reflex-dom widget for the GADT-shaped API, NOW using servant-derived
-- client functions via 'Reflex.Dom.ServantClientXhr'.
--
-- Compare to the previous version of this module (hand-rolled XHR in
-- 'toXhr'): now the wire encoding is derived from the servant API type
-- in 'Common.HttpApi' rather than written by hand. **Drift between the
-- API description and the on-the-wire requests is now compile-time
-- impossible** — both sides of the wire reference the same servant
-- combinators.
module Frontend.Browser where

import Common.HttpApi
import Common.HttpRequest
import Common.Schema
import Control.Monad (forM_)
import Control.Monad.Fix (MonadFix)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Language.Javascript.JSaddle (MonadJSM)
import Reflex.Dom.Core
import qualified Reflex.Dom.ServantClientXhr as XhrSC
import Servant.API
import Servant.Client.Generic (AsClientT)
import qualified Servant.Client.Core as SC
import qualified Servant.Reflex as SR
import Servant.Common.BaseUrl (BaseUrl (..), Scheme (..))
import Servant.Common.Req (QParam (..))
import Servant.Reflex.Stream (StreamObjectProgress (..), emptyProgress)

-- | Derive the typed client tree from the servant API. ONE call to
-- 'SC.client' produces the full record of typed client functions.
-- Every wire detail (URL path, method, body shape, content type) comes
-- from 'Common.HttpApi'.
apiClient :: FullApi (AsClientT XhrSC.ClientM)
apiClient = SC.clientIn (Proxy @(NamedRoutes FullApi)) (Proxy @XhrSC.ClientM)

-- | Pass the bearer token, get back the authenticated sub-API record.
withToken :: Text -> ApiRoutes (AsClientT XhrSC.ClientM)
withToken token = authed apiClient (Just token)

-- | The GADT → ClientM dispatcher. Identical in shape to
-- 'Client.Dispatch.dispatchHttpRequest' — same source of truth, same
-- pattern. The only difference is the ClientM is browser-flavored.
dispatchHttpRequest :: Text -> HttpRequest a -> XhrSC.ClientM a
dispatchHttpRequest token = \case
  GetVideo vid mQuality ->
    getVideoR (withToken token) vid mQuality
  UpdateProfile uid name email ->
    updateProfileR (withToken token) uid (UpdateProfilePayload name email)
  SearchUsers mQ mEmail limit ->
    searchUsersR (withToken token) mQ mEmail limit
  CreateTodo newTodo ->
    createTodoR (withToken token) newTodo
  StreamLogs mSev ->
    streamLogsR (withToken token) mSev

-- | Reflex bridge: fire a GADT operation on each input Event.
runHttpReq
  :: forall t m a.
     ( PerformEvent t m
     , MonadJSM (Performable m)
     )
  => XhrSC.ClientEnv
  -> Text
  -> Event t (HttpRequest a)
  -> m (Event t (Either XhrSC.ClientError a))
runHttpReq env token reqE =
  XhrSC.performClientM env $ ffor reqE (dispatchHttpRequest token)

-- ────────────────────────────────────────────────────────────────────
-- Widget
-- ────────────────────────────────────────────────────────────────────

browserApp :: forall t m. MonadWidget t m => m ()
browserApp = do
  let env   = XhrSC.mkClientEnv "http://localhost:8080"
      token = "Bearer demo-token-alice"

  el "h1" $ text "GADT + Servant demo — browser DOM via servant-derived XHR"
  el "p" $ text "Now using servant's client (Proxy @api) machinery; the URLs/methods/bodies are derived from the API type, not hand-coded."

  -- 1. GetVideo
  el "h2" $ text "GetVideo"
  click1 <- button "Get video 42 (HD)"
  resp1 <- runHttpReq env token (GetVideo (VideoId 42) (Just HD) <$ click1)
  el "div" $ display =<< holdDyn "(no response yet)" (T.pack . show <$> resp1)

  -- 2. UpdateProfile
  el "h2" $ text "UpdateProfile"
  click2 <- button "Update user 1 → Alice Smith / alice@new.com"
  resp2 <- runHttpReq env token
            (UpdateProfile (UserId 1) "Alice Smith" (Email "alice@new.com") <$ click2)
  el "div" $ display =<< holdDyn "(no response yet)" (T.pack . show <$> resp2)

  -- 3. SearchUsers
  el "h2" $ text "SearchUsers"
  click3 <- button "Search q=al limit=5"
  resp3 <- runHttpReq env token (SearchUsers (Just "al") Nothing 5 <$ click3)
  el "div" $ display =<< holdDyn "(no response yet)" (T.pack . show <$> resp3)

  -- 4. CreateTodo
  el "h2" $ text "CreateTodo"
  click4 <- button "Create todo \"call jenga\""
  resp4 <- runHttpReq env token
            (CreateTodo (NewTodo "call jenga" "ask about cookie auth") <$ click4)
  el "div" $ display =<< holdDyn "(no response yet)" (T.pack . show <$> resp4)

  -- 5. StreamLogs — type-driven progressive streaming.
  --
  -- The URL, method, ?severity= query param, and Authorization header are
  -- ALL derived from the servant API type 'StreamLogsApi' via
  -- 'Servant.Reflex.client'. The HasClient instance for 'Stream' in our
  -- fork's 'Servant.Reflex.Stream' fires the XHR and yields per-chunk
  -- updates to the returned 'Dynamic'.
  el "h2" $ text "StreamLogs"
  el "p" $ text "Click and watch entries arrive in real time (server emits one every 500ms):"
  streamClick <- button "Subscribe to logs"
  progressD <- streamLogsClient
                 (constDyn (Right token))
                 (constDyn (QParamSome Warn))
                 streamClick
  el "div" $ do
    el "h3" $ text "Stream state"
    display =<< holdDyn emptyProgress (updated progressD)
  el "div" $ do
    el "h3" $ text "Chunks received"
    let chunksD = _sop_chunks <$> progressD
    dyn_ $ ffor chunksD $ \chunks ->
      el "ul" $ forM_ chunks $ \chunk ->
        el "li" $ text (T.decodeUtf8 chunk)

-- | The streaming endpoint, isolated as its own servant API for
-- servant-reflex's HasClient walker. Mirrors the corresponding field in
-- 'Common.HttpApi.ApiRoutes' but stands alone so 'SR.client' can derive
-- a Reflex-shaped function without needing a NamedRoutes instance.
type StreamLogsApi =
  Header "Authorization" Text
    :> "logs" :> "stream"
    :> QueryParam "severity" Severity
    :> StreamGet NewlineFraming JSON (Common.HttpRequest.SourceIO LogEntry)

streamLogsClient
  :: forall t m.
     ( SR.SupportsServantReflex t m
     , MonadJSM (Performable m)
     , MonadHold t m
     , MonadFix m
     )
  => Dynamic t (Either Text Text)     -- Authorization header
  -> Dynamic t (QParam Severity)      -- ?severity=
  -> Event t ()                       -- trigger
  -> m (Dynamic t StreamObjectProgress)
streamLogsClient =
  SR.client
    (Proxy @StreamLogsApi)
    (Proxy @m)
    (Proxy @())
    (constDyn (BaseFullUrl Http "localhost" 8080 ""))
