# Functions — 35 (new or changed signatures only)

Ledger `Cardano.Wallet.Tools.Ledger.Rules`:

- `compileRuleSet :: RuleSetSources -> Either RuleSetRefusal RuleSet`
  — sources: rule set path, parsed manifest, shape files `[(FilePath, ByteString)]`,
  overlay `Maybe (FilePath, ByteString)`, blueprints `[(script hash, FilePath, ByteString)]`.
- `evaluateBundle :: RuleSet -> Bundle -> Either BundleRulesRefusal [TransactionReport]`
  — pure; evidence first, then every transaction.
- `assetFlowLines :: Maybe RuleSet -> BundleTransaction -> Either Text [Text]`
- `renderRuleSetRefusal :: RuleSetRefusal -> Text`
- `renderBundleRulesRefusal :: BundleRulesRefusal -> [Text]`
- `renderTransactionReport :: TransactionReport -> [Text]`

Ledger changed: `signerView :: Maybe RuleSet -> Bundle -> [Text]`;
`BundleCheckOptions` gains `bundleCheckRules :: Maybe RuleSet` or the run takes it
as an argument (owner's choice).

Wallet `Cardano.Wallet.Tools.Wallet.RuleSet`:

- `loadRuleSet :: FilePath -> IO (Either Text RuleSet)` — reads the file and every
  file it names, resolves relative paths, calls `compileRuleSet`.

Wallet `Settings`: `rulesFile :: Parser (Maybe FilePath)`.

Names may be refined by the owner; argument and result types and purity may not
without a contract change.
