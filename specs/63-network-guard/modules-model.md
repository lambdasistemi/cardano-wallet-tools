# Modules — 63

| Module | Change | Responsibility after the change |
|---|---|---|
| `Cardano.Wallet.Tools.Ledger.Bundle` | changed | the offline checks also refuse transaction and signer addresses of the other kind of network; `signersOnOtherNetwork` is absorbed or kept only if still called |
| `Cardano.Wallet.Tools.Ledger.Bundle.Types` | changed | `BundleRefusal` carries the two network refusals (data-model) |
| `Cardano.Wallet.Tools.Ledger.Resolution` | read | source of the resolved outputs of a version 2 bundle; no new responsibility |
| `Cardano.Wallet.Tools.Ledger.Address` | unchanged or extended | the network a magic names; the network an address names |
| `Cardano.Wallet.Tools.Wallet.Command.BundleCheck` | changed | reads the optional network magic and compares it with the declared one |
| `Cardano.Wallet.Tools.Wallet.Command.Submit` | changed | drops its own signer-network test; keeps the provider question |
| `Cardano.Wallet.Tools.Wallet.Command.Send` | changed | a network refusal of the candidate is a send refusal |
| `Cardano.Wallet.Tools.Wallet.Command.Sign` | unchanged unless the mismatch wording is shared with `bundle check` | |

Dependency direction unchanged: wallet commands depend on the ledger
checks, never the reverse.
