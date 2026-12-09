module Cardano.Faucet.Web.AuthSpec (spec) where

import Cardano.Faucet.Types
import Cardano.Faucet.Web (checkRateLimits)
import Cardano.Prelude
import Control.Concurrent.STM (TMVar, newTMVarIO, readTMVar, tryReadTMVar)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Test.Hspec

spec :: Spec
spec =
  describe "checkRateLimits" $
    forM_ [("recaptcha key", Recaptcha "default"), ("api key", ApiKey "test")] $
      \(label, key) -> context label $ do
        it "tracks send and delegation limits independently" $ do
          sends <- newTMVarIO mempty
          delegations <- newTMVarIO mempty
          let addresses = [RateLimitAddressNetwork "::1"]
              send = checkAt addresses key sends sendLimits
              delegate = checkAt addresses key delegations delegationLimits

          -- initial send
          send 0 `shouldReturn` RateLimitResultAllow
          -- delegation independent of send
          delegate 0 `shouldReturn` RateLimitResultAllow
          -- delegation before five minutes
          delegate 299 `shouldReturn` RateLimitResultDeny 1
          -- delegation after five minutes
          delegate 301 `shouldReturn` RateLimitResultAllow
          -- send still blocked after five minutes
          send 301 `shouldReturn` RateLimitResultDeny 86099
          -- send after one day
          send 86401 `shouldReturn` RateLimitResultAllow

        it "enforces the global limit across addresses" $ do
          globalState <- newTMVarIO mempty
          let globalLimits = ApiKeyRateLimits (RateLimit 60 2) (RateLimit 1 1)
              request seconds ip =
                checkAt [RateLimitAddressNetwork ip] key globalState globalLimits seconds

          -- first global slot
          request 0 "::1" `shouldReturn` RateLimitResultAllow
          -- second global slot
          request 10 "::2" `shouldReturn` RateLimitResultAllow

          historyBeforeDenial <- atomically $ readTMVar globalState
          -- global limit spans addresses
          request 20 "::3" `shouldReturn` RateLimitResultDeny 40
          -- denial preserves the TMVar and history
          ((== Just historyBeforeDenial) <$> atomically (tryReadTMVar globalState))
            `shouldReturn` True

          -- oldest access expires at window boundary
          request 60 "::3" `shouldReturn` RateLimitResultAllow
          -- second access still occupies a slot
          request 61 "::4" `shouldReturn` RateLimitResultDeny 9
          -- denial does not extend global cooldown
          request 70 "::4" `shouldReturn` RateLimitResultAllow

          -- expired global accesses are removed from stored history
          history <- atomically $ readTMVar globalState
          sum (fmap length (uhGlobal history)) `shouldBe` 2

sendLimits :: ApiKeyRateLimits
sendLimits = ApiKeyRateLimits (RateLimit 86400 10) (RateLimit 86400 1)

delegationLimits :: ApiKeyRateLimits
delegationLimits = ApiKeyRateLimits (RateLimit 300 5) (RateLimit 300 1)

start :: UTCTime
start = UTCTime (fromGregorian 2026 10 20) 0

checkAt ::
  [RateLimitAddress] ->
  ApiKey ->
  TMVar UsageHistory ->
  ApiKeyRateLimits ->
  NominalDiffTime ->
  IO RateLimitResult
checkAt addresses key limitState limits seconds =
  atomically $ checkRateLimits (addUTCTime seconds start) addresses key limitState limits
