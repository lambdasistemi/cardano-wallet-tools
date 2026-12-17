# Functions — 36 (new or changed signatures only)

Ledger `Cardano.Wallet.Tools.Ledger.Bundle`:

- `Bundle` gains `bundleProducers :: Maybe [Producer]` (Nothing: v1).
- `data Producer = Producer { producerIdentity :: ByteString, producerEnvelope :: TextEnvelope }`
- `BundleRefusal` gains one constructor per check of spec `named-refusals`;
  `renderBundleRefusal` renders each with its check name and a colon.
- `encodeBundle`, `decodeBundle`, `bundleRefusals`, `checkBundle`: same
  signatures; they cover v2.

Ledger `Cardano.Wallet.Tools.Ledger.Resolution` (new):

- `data Position = Spending | Collateral | Reference`
- `resolveBundle :: Bundle -> Either (NonEmpty BundleRefusal) Resolution`
  — pure; v1 gives the empty resolution (nothing resolved).
- `resolvedOutputs :: Resolution -> ByteString -> Map TxIn (TxOut ConwayEra)`
  — per target identity, every reference of every position.
- `referencedEvidence :: Resolution -> ByteString -> [(ByteString, [(TxIx, TxOut ConwayEra)])]`
  — per target identity, the producing transaction ids with only the
  referenced outputs.

Ledger `Cardano.Wallet.Tools.Ledger.Rules` (changed):

- `evaluateBundle :: RuleSet -> Bundle -> Either BundleRulesRefusal [TransactionReport]`
  — unchanged signature; resolves internally or takes a `Resolution`
  (owner's choice, pure either way).
- `assetFlowLines :: Maybe RuleSet -> Resolution -> BundleTransaction -> Either Text [Text]`
  (or an equivalent that gives the view the resolution).

Ledger `SignBundle`: `signerView` takes what it needs to show input rows.

Wallet `Command.Send`: no new public signature required; the producer read is
an internal step.

Names may be refined by the owner; argument and result types and purity may
not without a contract change.
