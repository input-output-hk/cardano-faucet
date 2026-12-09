module Cardano.FaucetSpec (spec) where

import Cardano.Api (AsType (..), deserialiseFromCBOR)
import Cardano.Prelude
import Data.ByteString qualified as ByteString
import Test.Hspec

spec :: Spec
spec =
  describe "txMonitor" $
    -- Transactions encode BLS verification keys and proofs of possession uncompressed.
    --
    -- Copied from the Dijkstra golden test verbatim from cardano-ledger leios 
    -- rc-2026w49a:
    --
    -- https://github.com/IntersectMBO/cardano-ledger/blob/7e72138b4b4979d6b3159ea5c3adcd2c290f9e7f/eras/dijkstra/impl/golden/tx.cbor
    --
    -- It includes a pool registration with a BLS key, added by
    -- addDijkstraBasedTxFeatures in Test.Cardano.Ledger.Dijkstra.Examples.
    it "decodes a Dijkstra transaction with an uncompressed BLS registration" $ do
      bytes <- ByteString.readFile "test/data/dijkstra-w49-tx.cbor"
      case deserialiseFromCBOR (AsTx AsDijkstraEra) bytes of
        Left err -> expectationFailure $ "Cannot decode transaction: " <> show err
        Right _ -> pure ()
