{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Reflex helpers: bridge servant-client calls into FRP.
--
-- Two primitives:
--
--   * 'performHttpRequest' — fires an HttpRequest each time the input
--     Event fires; emits the result. For non-streaming operations.
--
--   * 'subscribeStream' — spawns a streaming subscription each time the
--     input Event fires. Each Yield in the SourceIO becomes one tick on
--     the returned Event, brought into Reflex via 'newTriggerEvent'.
--
-- These are the only place where servant-client meets Reflex. Everything
-- above this module is pure FRP composition (foldDyn, leftmost, etc.).
module Client.Reflex where

import Client.Dispatch (withHttpRequest)
import Common.HttpRequest
import Common.Schema (LogEntry)
import Control.Concurrent (forkIO)
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Text (Text)
import Reflex
import qualified Servant.Types.SourceT as S
import Servant.Client.Streaming (ClientEnv, ClientError)

-- | Run one HttpRequest per input event firing. Emits results.
--
-- Non-streaming. Uses 'withHttpRequest' under the hood; the connection
-- scope is the duration of the request.
performHttpRequest
  :: ( PerformEvent t m
     , MonadIO (Performable m)
     )
  => ClientEnv
  -> Text
  -> Event t (HttpRequest a)
  -> m (Event t (Either ClientError a))
performHttpRequest env token reqE =
  performEvent $ ffor reqE $ \req ->
    liftIO $ withHttpRequest env token req pure

-- | Subscribe to a streaming endpoint. Each input event spawns a fresh
-- streaming connection; each Yield in the SourceIO fires the returned
-- event with one chunk.
--
-- Lifecycle: the subscription runs on a forked thread until the server
-- closes the stream (or this process exits). For cancellation, see
-- the IORef Bool pattern in the README.
subscribeStream
  :: forall t m a.
     ( PerformEvent t m
     , TriggerEvent t m
     , MonadIO (Performable m)
     )
  => ClientEnv
  -> Text
  -> Event t (HttpRequest (SourceIO a))
  -> m (Event t a)
subscribeStream env token startE = do
  (resultE, fire) <- newTriggerEvent
  performEvent_ $ ffor startE $ \req -> liftIO . void . forkIO $
    withHttpRequest env token req $ \case
      Left _err           -> pure ()
      Right (S.SourceT k) -> k (drain fire)
  pure resultE
  where
    drain :: (a -> IO ()) -> S.StepT IO a -> IO ()
    drain fire = \case
      S.Stop          -> pure ()
      S.Error _       -> pure ()
      S.Skip s        -> drain fire s
      S.Effect ms     -> ms >>= drain fire
      S.Yield x s     -> fire x >> drain fire s

-- Convenience: a typed alias for the StreamLogs case.
subscribeLogs
  :: ( PerformEvent t m
     , TriggerEvent t m
     , MonadIO (Performable m)
     )
  => ClientEnv
  -> Text
  -> Event t (HttpRequest (SourceIO LogEntry))
  -> m (Event t LogEntry)
subscribeLogs = subscribeStream
