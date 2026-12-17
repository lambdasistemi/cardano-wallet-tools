# Modules — 36

| module (new/changed) | responsibility | depends on |
|---|---|---|
| ledger `Cardano.Wallet.Tools.Ledger.Bundle` (changed) | v2 codec (`producers`), version follows producers; offline checks gain the resolution checks of spec `named-refusals` | `Envelope`, `Resolution` |
| ledger `Cardano.Wallet.Tools.Ledger.Resolution` (new) | pure: required references per position from decoded target bodies; exactly-one resolution against earlier targets and producers; body-hash identity on original bytes; the named refusals; the resolved output map and the referenced-output evidence per target | `Envelope`, cardano-ledger |
| ledger `Cardano.Wallet.Tools.Ledger.Rules` (changed) | per-target graph over the resolution (resolved inputs + referenced-output evidence, full ids); `resolved-inputs` satisfied by a resolved v2 bundle; typed-datums over evidence outputs; asset-flow lines with input rows | `Resolution`, tx-rdf-core, tx-rdf-rules |
| ledger `Cardano.Wallet.Tools.Ledger.SignBundle`, `Cli.Bundle`, `Submit` (changed as needed) | read v2; view with input rows; submit targets only | `Bundle`, `Rules` |
| wallet `Command.Send` (changed) | read producers through the backend's transactions read and write v2; fall back to v1 with one stderr line | ledger `Bundle`, lockness `Provider` |
| wallet `Command.Sign`, `Command.BundleCheck` (changed only if signatures change) | wiring | ledger |

Direction: wallet → ledger → tx-rdf-*. `Resolution` reads no file and touches
no network; nothing in ledger does. Placement inside this direction is the
owner's to refine; a different direction is a contract change.
Data rows: data-model.md. Signatures: functions-model.md.
