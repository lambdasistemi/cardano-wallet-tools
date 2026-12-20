# Plan — 52

Class: changes behaviour (rules that were refused now load). OWNER slice, small.

1. RED: the value-conservation package fixture and its unit test, failing at the
   current pin because the loader refuses the rule.
2. GREEN: move the pin; fix any API change of tx-rdf-core / tx-rdf-rules
   between 330822e and 10a5fd7 in cwt's code; goldens and docs.

Slice: `pin-ledger-rdf-0.5.2.0`.
