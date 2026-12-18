module Cardano.FaucetSpec (spec) where

import Cardano.Api (AsType (..), DijkstraEra, deserialiseFromCBOR)
import Cardano.Api.Consensus (ConsensusBlockForEra)
import Cardano.Binary (decodeFull', serialize')
import Cardano.Prelude
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Term qualified as CBOR
import Codec.CBOR.Write qualified as CBOR
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Ouroboros.Consensus.Shelley.Ledger.Mempool (LocalTxMonitorTx)
import Test.Hspec

spec :: Spec
spec =
  describe "txMonitor" $ do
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

    -- W51 LocalTxMonitor uses the block form (including is_valid), unlike
    -- LocalTxSubmission's Dijkstra MempoolTx. Exercise the per-era decoder used
    -- by decodeNodeToClient, with independently framed transaction bytes.
    forM_ [True, False] $ \isValid ->
      it ("decodes a w51 monitor payload preserving is_valid=" <> show isValid) $ do
        bytes <- ByteString.readFile "test/data/dijkstra-w49-tx.cbor"
        -- The fixture is unchanged in w51's ledger revision
        -- 8261c3ff482d0c081d332144a2f8d90ddda480d1. It uses the three-field
        -- submission form. W51's monitor serves the block form, which appends
        -- the phase-2 flag after auxiliary data.
        case CBOR.deserialiseFromBytes CBOR.decodeTerm (LazyByteString.fromStrict bytes) of
          Right (remaining, CBOR.TList [body, witnesses, auxiliary]) -> do
            remaining `shouldBe` LazyByteString.empty
            let payload = CBOR.toStrictByteString $ CBOR.encodeTerm $
                  CBOR.TList [body, witnesses, auxiliary, CBOR.TBool isValid]
                framed = CBOR.toStrictByteString $ CBOR.encodeTag 24 <> CBOR.encodeBytes payload
            case decodeFull' @(LocalTxMonitorTx (ConsensusBlockForEra DijkstraEra)) framed of
              Left err -> expectationFailure $ "Cannot decode w51 monitor payload: " <> show err
              Right tx -> serialize' tx `shouldBe` framed
          Left err -> expectationFailure $ "Cannot decode fixture CBOR: " <> show err
          Right _ -> expectationFailure "Expected a three-field Dijkstra submission fixture"
