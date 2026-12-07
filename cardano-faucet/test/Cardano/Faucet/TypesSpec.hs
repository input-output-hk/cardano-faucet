{-# LANGUAGE QuasiQuotes #-}

module Cardano.Faucet.TypesSpec (spec) where

import Cardano.Faucet.Types
import Cardano.Prelude
import Data.Aeson (Result (..), Value, fromJSON)
import Data.Aeson.QQ.Simple (aesonQQ)
import Test.Hspec

-- ApiKeyValue deliberately has no Show, so project fields out of the decoded Result
spec :: Spec
spec =
  describe "ApiKeyValue FromJSON" $ do
    it "falls back to rate_limits when delegation_rate_limits is absent" $
      (akvDelegationRateLimit <$> fromJSON legacyJson)
        `shouldBe` Success (ApiKeyRateLimits (RateLimit 86_400 10) (RateLimit 86_400 1))

    it "falls back to rate_limits when delegation_rate_limits is null" $
      (akvDelegationRateLimit <$> fromJSON nullOverrideJson)
        `shouldBe` Success (ApiKeyRateLimits (RateLimit 86_400 10) (RateLimit 86_400 1))

    it "leaves rate_limits unchanged when delegation_rate_limits is set" $
      (akvRateLimits <$> fromJSON explicitJson)
        `shouldBe` Success (ApiKeyRateLimits (RateLimit 86_400 10) (RateLimit 86_400 1))

    it "applies delegation_rate_limits when set" $
      (akvDelegationRateLimit <$> fromJSON explicitJson)
        `shouldBe` Success (ApiKeyRateLimits (RateLimit 300 5) (RateLimit 300 1))

    it "defaults delegate permission to false" $
      (akvCanDelegate <$> fromJSON nullOverrideJson) `shouldBe` Success False

legacyJson :: Value
legacyJson =
  [aesonQQ|
    {
      "api_key": "test",
      "lovelace": 10000200000,
      "rate_limits": {
        "per_address": 86400,
        "global": {
          "window": 86400,
          "limit": 10
        }
      },
      "delegate": true
    }
  |]

explicitJson :: Value
explicitJson =
  [aesonQQ|
    {
      "api_key": "test",
      "lovelace": 10000200000,
      "rate_limits": {
        "per_address": 86400,
        "global": {
          "window": 86400,
          "limit": 10
        }
      },
      "delegation_rate_limits":{
        "per_address": 300,
        "global": {
          "window": 300,
          "limit": 5
        }
      },
      "delegate":true
    }
  |]

nullOverrideJson :: Value
nullOverrideJson =
  [aesonQQ|
    {
      "api_key": "test",
      "lovelace": 10000200000,
      "rate_limits": {
        "per_address": 86400,
        "global": {
          "window": 86400,
          "limit": 10
        }
      },
      "delegation_rate_limits": null
    }
  |]
