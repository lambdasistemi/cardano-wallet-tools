# Modules — 35

| module (new/changed) | responsibility | depends on |
|---|---|---|
| ledger `Cardano.Wallet.Tools.Ledger.Rules` (new) | compile a rule set from sources in memory; evidence check; per-transaction graph; validation of every transaction; render refusals, results and the asset-flow view. Pure: no IO. | tx-rdf-core, tx-rdf-rules, ledger `Bundle`, `Envelope` |
| ledger `Cardano.Wallet.Tools.Ledger.SignBundle` (changed) | signer view takes the asset-flow lines in place of builder claims | `Rules` |
| ledger `Cardano.Wallet.Tools.Ledger.Cli.Bundle` (changed) | `bundle check` evaluates the rule set when one is supplied | `Rules` |
| wallet `Cardano.Wallet.Tools.Wallet.RuleSet` (new) | read the rule set file and the files it names, resolve relative paths, hand sources to `Rules`; the only rule-set IO | ledger `Rules` |
| wallet `Settings` (changed) | the `rules` setting | — |
| wallet `Command.Sign`, `Command.BundleCheck`, `Wallet` (changed) | wire the setting; order of refusals | `RuleSet` |

Direction: wallet → ledger → tx-rdf-*. Nothing in ledger reads a file.
Data rows: data-model.md. Signatures: functions-model.md.
Placement is the owner's to refine inside this direction; a different direction
is a contract change.
