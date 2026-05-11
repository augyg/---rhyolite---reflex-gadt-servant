{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}
-- | `RunClient`+`RunStreamingClient` instance over reflex-dom XHR, plus a
-- Reflex-native progressive streaming primitive.
--
-- Two things in this module:
--
--   * 'ClientM' / 'RunClient' / 'performClientM' — the typed servant-derived
--     client over XHR. Use for non-streaming endpoints. The
--     'RunStreamingClient' instance is degraded: it waits for the full
--     response then yields it as a single chunk, because servant's SourceT
--     interface isn't FRP-shaped.
--
--   * 'performStreamingRequest' / 'StreamObjectProgress' — a Reflex-native
--     progressive streaming primitive. Returns a 'Dynamic' that ticks each
--     time the XHR's @progress@ event fires; consumers can render it as
--     a live-updating view. Use this when you actually want to see bytes
--     as they arrive over the wire in the browser.
module Reflex.Dom.ServantClientXhr
  ( -- * Environment
    ClientEnv
  , mkClientEnv
    -- * The monad
  , ClientM
  , ClientError
  , runClientM
    -- * Reflex bridge for non-streaming
  , performClientM
    -- * Reflex-native progressive streaming
  , StreamObjectProgress (..)
  , StreamStatus (..)
  , emptyProgress
  , performStreamingRequest
  ) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (when)
import Control.Monad.Catch (MonadThrow (..))
import Control.Monad.Except (ExceptT, MonadError, runExceptT, throwError)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT, ask, lift, runReaderT)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import Data.Bifunctor (bimap)
import Data.Default (def)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified GHCJS.DOM.EventM as EventM
import qualified GHCJS.DOM.XMLHttpRequest as XR
import qualified GHCJS.DOM.XMLHttpRequestEventTarget as XRET
import Language.Javascript.JSaddle (JSM, MonadJSM, liftJSM)
import Lens.Micro ((&), (.~))
import qualified Network.HTTP.Media as Media
import qualified Network.HTTP.Types as HTTP
import Reflex
import Reflex.Dom.Xhr
import qualified Servant.Client.Core as SC
import qualified Servant.Types.SourceT as ST

-- ────────────────────────────────────────────────────────────────────
-- Common types
-- ────────────────────────────────────────────────────────────────────

type ClientError = SC.ClientError

newtype ClientEnv = ClientEnv { _clientEnvBaseUrl :: Text }
  deriving stock (Show, Eq)

mkClientEnv :: Text -> ClientEnv
mkClientEnv = ClientEnv

newtype ClientM a = ClientM
  { unClientM :: ReaderT ClientEnv (ExceptT ClientError JSM) a }
  deriving newtype
    ( Functor, Applicative, Monad, MonadIO, MonadJSM
    , MonadReader ClientEnv, MonadError ClientError
    )

instance MonadThrow ClientM where
  throwM = liftIO . throwM

-- ────────────────────────────────────────────────────────────────────
-- RunClient (non-streaming)
-- ────────────────────────────────────────────────────────────────────

instance SC.RunClient ClientM where
  runRequestAcceptStatus mAccept req = do
    env <- ask
    let xhrReq = toXhrRequest (_clientEnvBaseUrl env) req
    xhrResp <- liftJSM (sendXhrAndWait xhrReq)
    let resp = fromXhrResponse xhrResp
        statusOK = case mAccept of
          Nothing       -> HTTP.statusIsSuccessful (SC.responseStatusCode resp)
          Just statuses -> SC.responseStatusCode resp `elem` statuses
    if statusOK
      then pure resp
      else throwError
             (SC.FailureResponse (bimap (const ()) (const placeholderUrl) req) resp)
    where
      placeholderUrl =
        (SC.BaseUrl SC.Http "localhost" 0 "", BS.empty)

  throwClientError = throwError

sendXhrAndWait :: XhrRequest BS.ByteString -> JSM XhrResponse
sendXhrAndWait req = do
  mvar <- liftIO newEmptyMVar
  _    <- newXMLHttpRequest req (\resp -> liftIO (putMVar mvar resp))
  liftIO (takeMVar mvar)

-- ────────────────────────────────────────────────────────────────────
-- RunStreamingClient — DEGRADED.
--
-- We can't yield chunks-as-they-arrive through SourceT here, because
-- the servant API (withStreamingRequest :: ... -> (StreamingResponse ->
-- IO r) -> m r) wants synchronous-shaped control flow, and the only way
-- to get progressive chunks via XHR is async event callbacks. The two
-- don't compose without a separate thread + STM (which we did earlier
-- and the user pushed back on as fighting the FRP model).
--
-- For true progressive streaming, use 'performStreamingRequest' below.
-- This instance exists so APIs containing 'StreamGet' compile; it
-- works correctly (returns the right bytes) just not progressively.
-- ────────────────────────────────────────────────────────────────────

instance SC.RunStreamingClient ClientM where
  withStreamingRequest req k = do
    resp <- SC.runRequestAcceptStatus Nothing req
    let bodyBS = LBS.toStrict (SC.responseBody resp)
        source = ST.fromStepT (ST.Yield bodyBS ST.Stop)
        streamingResp = resp { SC.responseBody = source }
    liftIO (k streamingResp)

-- ────────────────────────────────────────────────────────────────────
-- Run + perform helpers
-- ────────────────────────────────────────────────────────────────────

runClientM :: ClientM a -> ClientEnv -> JSM (Either ClientError a)
runClientM action env = runExceptT (runReaderT (unClientM action) env)

performClientM
  :: ( PerformEvent t m
     , MonadJSM (Performable m)
     )
  => ClientEnv
  -> Event t (ClientM a)
  -> m (Event t (Either ClientError a))
performClientM env actionE =
  performEvent $ ffor actionE $ \action ->
    liftJSM (runClientM action env)

-- ────────────────────────────────────────────────────────────────────
-- Progressive streaming, FRP-native
-- ────────────────────────────────────────────────────────────────────

-- | The lifecycle status of a streaming request.
data StreamStatus
  = StreamLoading              -- request open, chunks arriving
  | StreamDone                 -- readyState 4, complete
  | StreamErrored Text         -- network error / abort
  deriving (Show, Eq)

-- | The accumulated state of an in-progress streaming response.
-- Each XHR @progress@ event ticks the carrying Dynamic with a new value.
data StreamObjectProgress = StreamObjectProgress
  { _sop_chunks     :: [BS.ByteString]   -- chunks received, oldest first
  , _sop_httpStatus :: Maybe Word        -- HTTP status, once known
  , _sop_status     :: StreamStatus      -- overall lifecycle
  } deriving (Show, Eq)

emptyProgress :: StreamObjectProgress
emptyProgress = StreamObjectProgress [] Nothing StreamLoading

-- | The FRP-native progressive streaming primitive.
--
-- Each input event fires a new XHR. The returned 'Dynamic' updates each
-- time the XHR's @progress@ event ticks (per-chunk), with cumulative
-- state including each chunk received so far and the lifecycle status.
--
-- Use 'foldDyn' on @updated dynamicResult@ if you want to transform the
-- raw bytes into typed messages (e.g., decode newline-delimited JSON).
performStreamingRequest
  :: forall t m a.
     ( PerformEvent t m
     , TriggerEvent t m
     , MonadHold t m
     , MonadFix m
     , MonadJSM (Performable m)
     , IsXhrPayload a
     )
  => Event t (XhrRequest a)
  -> m (Dynamic t StreamObjectProgress)
performStreamingRequest reqE = mdo
  (chunkE, fireChunk)         <- newTriggerEvent
  (statusE, fireStatus)       <- newTriggerEvent
  (finalStatusE, fireFinal)   <- newTriggerEvent

  performEvent_ $ ffor reqE $ \req -> liftJSM $ do
    posRef <- liftIO (newIORef 0)

    let pushNew xhr = do
          mText <- XR.getResponseText xhr
          case mText of
            Nothing  -> pure ()
            Just txt -> do
              pos <- liftIO (readIORef posRef)
              let total = T.length txt
              when (total > pos) $ do
                let chunk = TE.encodeUtf8 (T.drop pos txt)
                liftIO $ do
                  writeIORef posRef total
                  fireChunk chunk

    -- Create XHR via reflex-dom (handles open/send + reflex-dom's own
    -- onreadystatechange for the final response). Then attach our own
    -- progress listener for incremental updates.
    xhr <- newXMLHttpRequestWithError req $ \case
      Left err -> liftIO (fireFinal (StreamErrored (T.pack (show err))))
      Right _  -> pure ()  -- final flush handled below by the load listener

    -- Each `progress` event fires when the browser receives more bytes:
    _ <- EventM.on xhr XRET.progress $ liftJSM (pushNew xhr)

    -- The `load` event fires once when the response is complete:
    _ <- EventM.on xhr XRET.load $ liftJSM $ do
           pushNew xhr   -- final flush
           s <- XR.getStatus xhr
           liftIO $ do
             fireStatus (fromIntegral s)
             fireFinal StreamDone

    -- Errors:
    _ <- EventM.on xhr XRET.error $ liftJSM $
           liftIO (fireFinal (StreamErrored "network error"))

    pure ()

  -- Fold all the lifecycle events into the Dynamic:
  let onChunk  c   sop = sop { _sop_chunks     = _sop_chunks sop ++ [c] }
      onStatus s   sop = sop { _sop_httpStatus = Just s }
      onFinal  fs  sop = sop { _sop_status     = fs }

      updates = mergeWith (.)
        [ onChunk  <$> chunkE
        , onStatus <$> statusE
        , onFinal  <$> finalStatusE
        ]

  foldDyn ($) emptyProgress updates

-- ────────────────────────────────────────────────────────────────────
-- Request / response translation
-- ────────────────────────────────────────────────────────────────────

toXhrRequest :: Text -> SC.Request -> XhrRequest BS.ByteString
toXhrRequest base req = XhrRequest method url config
  where
    method = TE.decodeUtf8 (SC.requestMethod req)
    pathBS  = LBS.toStrict $ BB.toLazyByteString (SC.requestPath req)
    queryBS = HTTP.renderQuery True (toList (SC.requestQueryString req))
    url     = base <> TE.decodeUtf8 pathBS <> TE.decodeUtf8 queryBS

    (body, contentTypeHeader) = case SC.requestBody req of
      Nothing      -> ("", [])
      Just (b, mt) ->
        ( renderRequestBody b
        , [("Content-Type", TE.decodeUtf8 (Media.renderHeader mt))]
        )

    acceptHeader =
      let accepts = toList (SC.requestAccept req)
      in if null accepts then [] else
           [("Accept", T.intercalate "," (TE.decodeUtf8 . Media.renderHeader <$> accepts))]

    extraHeaders =
      [ (TE.decodeUtf8 (CI.original name), TE.decodeUtf8 val)
      | (name, val) <- toList (SC.requestHeaders req)
      ]

    config = def
      & xhrRequestConfig_sendData .~ body
      & xhrRequestConfig_headers  .~ Map.fromList
          (contentTypeHeader <> acceptHeader <> extraHeaders)
      & xhrRequestConfig_responseHeaders .~ AllHeaders

renderRequestBody :: SC.RequestBody -> BS.ByteString
renderRequestBody = \case
  SC.RequestBodyLBS lbs  -> LBS.toStrict lbs
  SC.RequestBodyBS bs    -> bs
  SC.RequestBodySource _ -> BS.empty

fromXhrResponse :: XhrResponse -> SC.Response
fromXhrResponse xhr = SC.Response
  { SC.responseStatusCode  = HTTP.mkStatus (fromIntegral (_xhrResponse_status xhr)) ""
  , SC.responseHeaders     = Seq.fromList
      [ (CI.mk (TE.encodeUtf8 (CI.original k)), TE.encodeUtf8 v)
      | (k, v) <- Map.toList (_xhrResponse_headers xhr)
      ]
  , SC.responseHttpVersion = HTTP.http11
  , SC.responseBody        = bodyLBS
  }
  where
    bodyLBS = case _xhrResponse_responseText xhr of
      Nothing -> LBS.empty
      Just t  -> LBS.fromStrict (TE.encodeUtf8 t)
