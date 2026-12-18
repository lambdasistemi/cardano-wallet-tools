# Functions — 40

| function | arguments | result | constraint |
|---|---|---|---|
| `rulesDirectory` (Settings, replaces `rulesFile`) | — | `Parser (Maybe FilePath)` | metavar `DIR` |
| `rulesIdentity` (Settings, new) | — | `Parser (Maybe PackageIdentity)` | parse with `parsePackageIdentity`; usage refusal names the setting |
| `loadRules` (wallet, new; owner may place it) | `pinned :: Maybe PackageIdentity`, `directory :: FilePath` | `IO (Either Text RuleSetPackage)` | only calls `loadRuleSetPackage`; Left is the package refusal line |
| `evaluateBundle` (ledger `Rules`, changed) | `package :: RuleSetPackage`, `bundle :: Bundle` | as today with `RuleSetPackage` in place of `RuleSet` | same verdicts as base |
| `packageLine` (ledger `Rules`, new) | `package :: RuleSetPackage` | `Text` | the package line of data-model |
| `identityLine` (ledger `Rules`, new) | `package :: RuleSetPackage` | `Text` | the identity line of data-model |
| `assetFlowLines`, `signerView` (changed) | `RuleSetPackage` in place of `RuleSet` | as today | names from the package overlay |

Removed: `loadRuleSet`, `parseManifest`, `compileRuleSet`,
`renderRuleSetRefusal`, `compileOverlay` (wallet), `maxSourceBytes`.
