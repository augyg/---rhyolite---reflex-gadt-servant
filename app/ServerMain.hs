{-# LANGUAGE OverloadedStrings #-}
module Main where

import Common.HttpApi (fullApi)
import Network.Wai.Handler.Warp (run)
import Network.Wai.Middleware.Cors
  (CorsResourcePolicy (..), cors, simpleCorsResourcePolicy)
import Server.Dispatch (fullServer)
import Servant (serve)

main :: IO ()
main = do
  let port = 8080
  putStrLn $ "Listening on http://localhost:" <> show port
  run port $ cors (const (Just corsPolicy)) $ serve fullApi fullServer

-- | Allow the browser-resident reflex-dom client at localhost:9000 to
-- call our API. Permissive for the demo; tighten for production.
corsPolicy :: CorsResourcePolicy
corsPolicy = simpleCorsResourcePolicy
  { corsRequestHeaders = ["Authorization", "Content-Type"]
  , corsMethods        = ["GET", "POST", "PUT", "DELETE", "OPTIONS"]
  , corsOrigins        = Nothing  -- Nothing = Allow-Origin: *
  }
