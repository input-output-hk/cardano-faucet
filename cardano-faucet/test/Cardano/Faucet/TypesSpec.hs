{-# LANGUAGE QuasiQuotes #-}

module Cardano.Faucet.TypesSpec (spec) where

import Cardano.Faucet.Types
import Cardano.Api (serialiseToRawBytes)
import Cardano.Prelude
import Data.Aeson (Result (..), Value, fromJSON, object, (.=))
import Data.Aeson.QQ.Simple (aesonQQ)
import Data.Text qualified as Text
import Test.Hspec

-- ApiKeyValue deliberately has no Show, so project fields out of the decoded Result
spec :: Spec
spec = do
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

  describe "FaucetToken FromJSON" $ do
    forM_ ["", "Sundae", Text.replicate 32 "a", Text.replicate 16 "é"] $ \name ->
      it ("preserves UTF-8 token bytes for " <> show name) $
        case fromJSON (mintTokenJson name) of
          Success (FaucetMintToken (_, assetName, _)) ->
            serialiseToRawBytes assetName `shouldBe` encodeUtf8 name
          other -> expectationFailure $ "Cannot parse valid token name: " <> show other

    forM_ [Text.replicate 33 "a", Text.replicate 17 "é"] $ \name ->
      it ("rejects token names exceeding 32 UTF-8 bytes: " <> show name) $
        case fromJSON (mintTokenJson name) :: Result FaucetToken of
          Error _ -> pure ()
          Success _ -> expectationFailure "Accepted oversized token name"

mintTokenJson :: Text -> Value
mintTokenJson name = object
  [ "policy_index" .= (0 :: Word32)
  , "quantity" .= (1 :: Int)
  , "token" .= name
  ]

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
