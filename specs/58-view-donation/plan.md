# Plan — 58

OWNER slice `view-donation`. RED: goldens and per-requirement cases failing at the current pin (v0.6.0.0: no donation row; the view reader refuses an escaped datum error). GREEN: move the pin to v0.6.1.1; the donation line in the signer view (`Cardano.Wallet.Tools.Ledger.SignView`) and the own-flow total; docs.
The PR for issue 55 (scripts, certificates, withdrawals) also edits SignView and is not merged: whichever merges second takes origin/main by a signed merge.
