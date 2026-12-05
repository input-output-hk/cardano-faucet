module Main (main) where

import Prelude
import Cardano.Api (AsType (AsDijkstraEra, AsTx), deserialiseFromCBOR)
import Data.ByteString qualified as BS
import System.Exit (die)

-- Decode independently produced bytes, rather than round-tripping our own codec:
-- the w42 codec could round-trip itself but could not read w49 BLS registrations.
main :: IO ()
main = do
  bytes <- BS.readFile "test/fixtures/dijkstra-w49-tx.cbor"
  case deserialiseFromCBOR (AsTx AsDijkstraEra) bytes of
    Left err -> die $ "Cannot decode w49 Dijkstra transaction with BLS registration: " <> show err
    Right _ -> putStrLn "Decoded w49 Dijkstra transaction with uncompressed BLS registration"
