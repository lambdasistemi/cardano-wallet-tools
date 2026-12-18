# Modules — 40

| module (new/changed/removed) | responsibility | depends on |
|---|---|---|
| wallet `Cardano.Wallet.Tools.Wallet.RuleSet` (removed) | — | — |
| wallet `Settings` (changed) | `rulesDirectory` (renamed from `rulesFile`), `rulesIdentity` settings; usage refusals of identity-setting | optparse settings layer |
| wallet `Command.BundleCheck`, `Command.Sign` (changed) | call the loader with the pin; render a package refusal; print the package line (check) and the identity line (sign review) | tx-rdf-core `Cardano.Tx.RuleSet`, ledger `Rules` |
| ledger `Cardano.Wallet.Tools.Ledger.Rules` (changed) | evaluation of a bundle under a `RuleSetPackage`: evidence, typed datums, graph per transaction judged by `validateWithPackage`, reports, asset-flow names; package lines for display. No reading, parsing or compiling of rule set files | tx-rdf-core, tx-rdf-rules, `Resolution` |
| ledger `Cli.Bundle`, `SignBundle` (changed only as signatures require) | wiring | `Rules` |
| test support `Support.Rules` (changed) | writes packages (manifest, rules, examples) | tx-rdf-core |

Direction: wallet → ledger → tx-rdf-*. Ledger reads no file. Placement inside
this direction is the owner's to refine; a reader of rule set files anywhere
in this repository is a contract break.
Data: data-model.md. Signatures: functions-model.md.
