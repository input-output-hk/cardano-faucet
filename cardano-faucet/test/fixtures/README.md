# Dijkstra transaction decoding fixture

`dijkstra-w49-tx.cbor` is copied unchanged from
[`eras/dijkstra/impl/golden/tx.cbor` in cardano-ledger at `7e72138b4b4979d6b3159ea5c3adcd2c290f9e7f`](https://github.com/IntersectMBO/cardano-ledger/blob/7e72138b4b4979d6b3159ea5c3adcd2c290f9e7f/eras/dijkstra/impl/golden/tx.cbor),
the ledger revision pinned by ouroboros-leios rc-2026w49a. The upstream source is
Apache-2.0 licensed.

The example includes a pool registration carrying a BLS verification key and proof
of possession, added by `addDijkstraBasedTxFeatures` in
`Test.Cardano.Ledger.Dijkstra.Examples`. W49 encodes those values uncompressed.
The faucet's former w42 codec cannot decode that format, causing its local
transaction monitor to fail when it encounters such a transaction in the mempool.

The `tx-codec` test checks decoding these independent bytes with the faucet's
cardano-api dependency. This tests serialization compatibility, not transaction
validity, node connectivity, or live submission.
