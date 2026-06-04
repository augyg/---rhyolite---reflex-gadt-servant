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
-- | reflex-dom widget. Non-streaming endpoints go through
-- 'Reflex.Dom.ServantClientXhr.ClientM' (servant-client-core's
-- 'HasClient'); the streaming endpoint goes through
-- 'Servant.Reflex.client' (servant-reflex's 'HasClient', plus our new
-- 'Stream' instance). Wire shapes for both come from 'Common.HttpApi'.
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
import Reflex.Dom.JSaddleStreaming
  (StreamObjectProgress (..), emptyProgress, performStreamingFromClient)
import qualified Reflex.Dom.ServantClientXhr as XhrSC
import Servant.API
import qualified Servant.Client.Core as SC
import Servant.Client.Generic (AsClientT)
import qualified Servant.Client.JSaddle as JSC
import Servant.Client.JSaddle.Streaming (captureRequest)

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

browserApp
  :: forall t m.
     ( DomBuilder t m
     , PostBuild t m
     , MonadHold t m
     , MonadFix m
     , PerformEvent t m
     , TriggerEvent t m
     , Adjustable t m
     , MonadJSM (Performable m)
     )
  => m ()
browserApp = do
  let env   = XhrSC.mkClientEnv "http://localhost:8080"
      jsEnv = JSC.mkClientEnv (SC.BaseUrl SC.Http "localhost" 8080 "")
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

  -- 5. StreamLogs — progressive streaming. The streaming endpoint's
  -- wire shape (URL, query, headers) is derived from
  -- 'AuthedStreamLogsApi' via servant-client-core's HasClient walker;
  -- 'captureRequest' runs that walker through a dummy monad that
  -- captures the resulting 'Request' instead of executing it. The
  -- 'Request' is then handed to 'performStreamingFromClient', which
  -- fires the XHR via servant-jsaddle's streaming primitive and folds
  -- chunk events into a 'Dynamic'.
  el "h2" $ text "StreamLogs"
  el "p" $ text "Click and watch entries arrive in real time (server emits one every 500ms):"
  streamClick <- button "Subscribe to logs"
  progressD <- performStreamingFromClient jsEnv
                 (captureRequest (Proxy @AuthedStreamLogsApi)
                    (Just token) (Just Warn))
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
