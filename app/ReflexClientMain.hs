{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Reflex FRP client over plain HTTP.
--
-- Same operations as the (non-Reflex) ClientMain demo, but driven via a
-- Reflex network running in reflex-basic-host. Demonstrates:
--
--   1. Firing GADT operations on FRP events (post-build).
--   2. Bridging a streaming SourceIO into an Event t LogEntry.
--   3. Folding stream events into a Dynamic t [LogEntry] + Dynamic t Int.
--   4. Using normal FRP combinators (foldDyn, updated, ffilter) on results.
--   5. Quitting cleanly when the count Dynamic hits 10.
module Main where

import Client.Reflex
import Common.HttpRequest
import Common.Schema
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Reflex
import Reflex.Host.Headless
import Servant.Client.Streaming (BaseUrl (..), ClientEnv, Scheme (..), mkClientEnv)

main :: IO ()
main = do
  putStrLn "═══════════════ Reflex FRP client over plain HTTP ═══════════════"
  putStrLn ""

  runHeadlessApp $ do
    env <- liftIO $ do
      manager <- newManager defaultManagerSettings
      pure $ mkClientEnv manager (BaseUrl Http "localhost" 8080 "")
    network env "Bearer demo-token-alice"

  putStrLn ""
  putStrLn "═══════════════ done ═══════════════"

network
  :: forall t m.
     ( Reflex t
     , MonadHold t m
     , MonadFix m
     , PostBuild t m
     , PerformEvent t m
     , TriggerEvent t m
     , MonadIO (Performable m)
     , MonadIO m
     )
  => ClientEnv
  -> Text
  -> m (Event t ())
network env token = mdo
  postBuildE <- getPostBuild

  -- ── 1. GetVideo — Capture + QueryParam ────────────────────
  videoE <- performHttpRequest env token $
    GetVideo (VideoId 42) (Just HD) <$ postBuildE
  performEvent_ $ ffor videoE $ \r ->
    liftIO $ putStrLn $ "[video]   " <> show r

  -- ── 2. UpdateProfile — split args repacked into body ──────
  updateE <- performHttpRequest env token $
    UpdateProfile (UserId 1) "Alice Smith" (Email "alice@new.com")
      <$ postBuildE
  performEvent_ $ ffor updateE $ \r ->
    liftIO $ putStrLn $ "[update]  " <> show r

  -- ── 3. SearchUsers — multi-query-params ───────────────────
  searchE <- performHttpRequest env token $
    SearchUsers (Just "al") Nothing 5 <$ postBuildE
  performEvent_ $ ffor searchE $ \r ->
    liftIO $ putStrLn $ "[search]  " <> show r

  -- ── 4. CreateTodo — 1:1 body record ───────────────────────
  todoE <- performHttpRequest env token $
    CreateTodo (NewTodo "call jenga" "ask about cookie auth") <$ postBuildE
  performEvent_ $ ffor todoE $ \r ->
    liftIO $ putStrLn $ "[todo]    " <> show r

  -- ── 5. StreamLogs — bridge a SourceIO into Event t LogEntry ──
  logE :: Event t LogEntry <- subscribeLogs env token $
    StreamLogs (Just Warn) <$ postBuildE

  -- ── 6. FRP COMPOSITION on the streaming events ──────────
  -- Keep the latest 10 entries (most-recent first):
  _logsD :: Dynamic t [LogEntry] <-
    foldDyn (\new acc -> take 10 (new : acc)) [] logE

  -- Count entries as they arrive:
  countD :: Dynamic t Int <- count logE

  -- Print each entry the moment it lands:
  performEvent_ $ ffor logE $ \entry ->
    liftIO $ putStrLn $ "[log]     "
                     <> show (_logEntry_time entry)
                     <> " ["
                     <> show (_logEntry_severity entry)
                     <> "] "
                     <> T.unpack (_logEntry_message entry)

  -- Print the running count after each new entry (proves the Dynamic ticks):
  performEvent_ $ ffor (updated countD) $ \n ->
    liftIO $ putStrLn $ "          (running count: " <> show n <> ")"

  -- ── 7. Quit when count reaches 10 (server emits 10 entries then stops) ──
  pure $ () <$ ffilter (== 10) (updated countD)
