{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# LANGUAGE NumericUnderscores #-}

{- HLINT ignore "Use let" -}

module Cardano.Faucet (main) where

import Cardano.Api (
  ShelleyBasedEra, 
 ) 
import Cardano.Api qualified as Api
import Cardano.Api.Byron ()
import Cardano.Faucet.Types (
  FaucetError (..),
  FaucetState (..),
  parseConfig,
  renderFaucetError,
 )
import Cardano.Faucet.Web
import Cardano.Prelude hiding ((%))
import Control.Concurrent.STM qualified as STM
import Control.Monad.Trans.Except.Extra (left)
import Data.Text qualified as Text
import Formatting (format, (%))
import Formatting.ShortFormatters hiding (b, f, l, x)
import Network.Wai.Handler.Warp
import Paths_cardano_faucet (getDataFileName)
import Protolude (print, readFile)
import Servant
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), hSetBuffering)
import Prelude qualified
import Control.Concurrent.Async (mapConcurrently_)
import Cardano.Faucet.Node (runNodeClient)

-- | Starts a cardano-node client and API server. The node client keeps track of the
-- Faucet's wallet and submits transactions whenever funds are requested. The API serves a
-- simple UI and endpoints to request funds.
main :: IO ()
main = do
  -- By default, GHC uses block buffering when stdout isn't a terminal (ie, systemd).
  -- Force line buffering to keep logs up-to-date.
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

  -- Look up runtime configuration
  dryRun <- (== Just "1") <$> lookupEnv "DRY_RUN"
  portStr <- fromMaybe "8090" <$> lookupEnv "PORT"
  configFilePath <- lookupEnv "CONFIG_FILE"
  -- $PORT has a default, but a specified value can still contain nonsense 
  -- (eg, "bogus-port"), so we still have to validate it.
  let port =
        fromMaybe 
          (panic $ "invalid $PORT: " <> toText portStr)
          (readMaybe portStr)

  -- To calculate the faucet state, we have to query the current node's era, so we pass
  -- this to query client. The API server waits for it to be filled before starting.
  stateVar <- STM.newEmptyTMVarIO

  result <- runExceptT $ do
    -- Parse the config file, an error is returned if $CONFIG_FILE is not set.
    configFile <- unmaybe configFilePath
    fsConfig <- parseConfig configFile

    Right sockPath <- liftIO readEnvSocketPath
    let
      runNodeClient' :: IO ()
      runNodeClient' = runNodeClient dryRun sockPath fsConfig stateVar

      runApiServer :: IO ()
      runApiServer = do
        Api.InAnyShelleyBasedEra era faucetState <- atomically $ STM.takeTMVar stateVar
        putStrLn $ format ("lovelace values for api keys " % sh) $ fsBucketSizes faucetState
        putStrLn $ "faucet address: " <> Api.serialiseAddress (fsOwnAddress faucetState)
        startApiServer era faucetState port

    -- Orchestrate node client and API server in separate threads. If either aborts, the
    -- other one exits.
    liftIO $
      mapConcurrently_ identity
        [ runNodeClient'
        , runApiServer
        ]

  either (putStrLn . renderFaucetError) pure result

-- | Evaluates a configuration 'FilePath'. If not present, it returns an error.
unmaybe :: Maybe Prelude.String -> ExceptT FaucetError IO Prelude.String
unmaybe (Just path) = pure path
unmaybe Nothing = left FaucetErrorConfigFileNotSet

-- | Reads $CARDANO_NODE_SOCKET_PATH environment variable. If unset, it returns an error.
readEnvSocketPath :: IO (Either Text Prelude.String)
readEnvSocketPath = do
  mEnvName <- lookupEnv envName
  case mEnvName of
    Just sPath -> return $ Right sPath
    Nothing -> return . Left $ Text.pack envName
  where
    envName :: Prelude.String
    envName = "CARDANO_NODE_SOCKET_PATH"

startApiServer ::
  ShelleyBasedEra era ->
  FaucetState era ->
  Port ->
  IO ()
startApiServer era faucetState port = do
  let
    -- Bind both ipv4 and ipv6
    settings = setTimeout 600 $ setHost "*6" $ setPort port defaultSettings
  index_path <- getDataFileName "index.html"
  print index_path
  index_html <- readFile index_path

  runSettings settings (app era faucetState index_html)

app :: ShelleyBasedEra era -> FaucetState era -> Text -> Application
app era faucetState indexHtml = serve faucetApi (faucetServer era faucetState indexHtml)
