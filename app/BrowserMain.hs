{-# LANGUAGE OverloadedStrings #-}
-- | jsaddle-warp entry point.
--
-- Runs the reflex-dom widget on port 9000. Open http://localhost:9000 in
-- a browser; the widget's Haskell logic runs on this process, talking to
-- the browser via WebSocket (jsaddle protocol).
--
-- The widget makes XHR calls to http://localhost:8080/api/* (cross-origin,
-- allowed by the CORS middleware on the server).
module Main where

import Frontend.Browser (browserApp)
import Language.Javascript.JSaddle.Warp (run)
import Reflex.Dom.Core (mainWidget)

main :: IO ()
main = do
  let port = 9000
  putStrLn $ "Open http://localhost:" <> show port <> " in your browser."
  putStrLn "(Make sure the api server is running on :8080 too.)"
  run port (mainWidget browserApp)
