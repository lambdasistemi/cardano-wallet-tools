# Plan — 65

Class: changes behaviour (rules that were refused now load). OWNER slice, small.

1. RED: the targetClass-and-or package fixture and its unit test, failing at the
   current pin (10a5fd7, v0.5.2.0) because the loader refuses the rule.
2. GREEN: move the pin; absorb the tx-rdf-rules 0.5.0.0 API changes in cwt's
   code; goldens and docs.

Slice: `pin-ledger-rdf-0.6.0.0`. The #55 slice (signer view) runs beside it in
its own worktree; this one merges first when it can.
