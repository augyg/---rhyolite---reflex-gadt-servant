{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Reflex bridge over 'Servant.Client.JSaddle.Streaming.sendStreamingRequest'.
--
-- Each input 'Event' fires a new streaming XHR through servant-jsaddle's
-- callback-based primitive; chunk / done / error events are bridged into
-- Reflex via 'newTriggerEvent' and folded into a 'Dynamic' that the
-- widget can render directly.
--
-- This is a thin wrapper — the actual XHR logic, chunk position
-- tracking, etc. live in 'Servant.Client.JSaddle.Streaming'.
module Reflex.Dom.JSaddleStreaming
  ( -- * Streaming-state types
    StreamObjectProgress (..)
  , StreamStatus (..)
  , emptyProgress
    -- * Reflex bridge
  , performStreamingRequest
  , performStreamingFromClient
  ) where

import           Control.Monad.Fix         (MonadFix)
import           Control.Monad.IO.Class    (liftIO)
import qualified Data.ByteString           as BS
import           Data.Text                 (Text)

import           Language.Javascript.JSaddle (MonadJSM, liftJSM)
import           Reflex                    hiding (Request)
import           Servant.Client.Core       (Request)
import           Servant.Client.JSaddle    (ClientEnv)
import           Servant.Client.JSaddle.Streaming
                 (CaptureRequest, StreamEvent (..), getRequest,
                  sendStreamingRequest)

-- ────────────────────────────────────────────────────────────────────
-- Streaming-state types
-- ────────────────────────────────────────────────────────────────────

-- Constructor names deliberately avoid the @Stream*@ prefix to dodge
-- a collision with the same-named 'StreamEvent' constructors from
-- 'Servant.Client.JSaddle.Streaming'.
data StreamStatus
  = Loading                    -- ^ Request open, chunks arriving.
  | Done                       -- ^ @load@ fired — complete.
  | Errored Text               -- ^ @error@ fired.
  deriving (Show, Eq)

data StreamObjectProgress = StreamObjectProgress
  { _sop_chunks     :: [BS.ByteString]
  , _sop_httpStatus :: Maybe Word
  , _sop_status     :: StreamStatus
  } deriving (Show, Eq)

emptyProgress :: StreamObjectProgress
emptyProgress = StreamObjectProgress [] Nothing Loading

-- ────────────────────────────────────────────────────────────────────
-- Reflex bridge
-- ────────────────────────────────────────────────────────────────────

-- | Fire a streaming request each time the input event ticks. The
-- returned 'Dynamic' accumulates chunks and lifecycle transitions.
performStreamingRequest
  :: ( PerformEvent t m
     , TriggerEvent t m
     , MonadHold t m
     , MonadFix m
     , MonadJSM (Performable m)
     )
  => ClientEnv
  -> Event t Request
  -> m (Dynamic t StreamObjectProgress)
performStreamingRequest env reqE = do
  (evtE, fire) <- newTriggerEvent
  performEvent_ $ ffor reqE $ \req -> liftJSM $
    sendStreamingRequest env req (liftIO . fire)
  let step ev sop = case ev of
        StreamChunk c -> sop { _sop_chunks     = _sop_chunks sop ++ [c] }
        StreamDone  s -> sop { _sop_httpStatus = Just s
                             , _sop_status     = Done }
        StreamFail  e -> sop { _sop_status     = Errored e }
  foldDyn step emptyProgress evtE

-- | Type-driven variant of 'performStreamingRequest'. Pass a
-- 'CaptureRequest' built from a typed servant client call (see
-- 'Servant.Client.JSaddle.Streaming.captureRequest'); the request's
-- URL, query, and headers are derived from the API type rather than
-- hand-coded.
--
-- > progressD <- performStreamingFromClient env
-- >   (captureRequest (Proxy @AuthedStreamLogsApi) (Just token) (Just Warn))
-- >   clickE
performStreamingFromClient
  :: ( PerformEvent t m
     , TriggerEvent t m
     , MonadHold t m
     , MonadFix m
     , MonadJSM (Performable m)
     )
  => ClientEnv
  -> CaptureRequest x
  -> Event t a
  -> m (Dynamic t StreamObjectProgress)
performStreamingFromClient env action trigE = case getRequest action of
  Just req -> performStreamingRequest env (req <$ trigE)
  Nothing  -> errorWithoutStackTrace
    "performStreamingFromClient: CaptureRequest did not invoke a RunClient method (degenerate API?)"
