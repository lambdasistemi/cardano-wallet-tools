# Tasks — 40

## Slice rule-set-packages

- [ ] one-loader — loader is the only reader; wallet RuleSet module and manifest/compile half of ledger Rules removed; old rules.json refused by the loader
- [ ] identity-setting — `--rules-identity` / `CWT_RULES_IDENTITY` / `rules-identity`, parse and usage refusals
- [ ] identity-pin — mismatch refused before any key, naming both identities (check 22, sign 25)
- [ ] identity-shown — sign review prints name, version, identity
- [ ] check-names-package — bundle check prints name, version, identity, vocabulary
- [ ] refusals-reach-user — every loader RefusalReason reaches check (22) and sign (25) with directory, file and reason
- [ ] evaluation-unchanged — verdicts, findings, evidence, typed datums, asset-flow names as at base; validateWithPackage
- [ ] fixtures-are-packages — unit and devnet fixtures are packages; every fixture package loads and its examples hold
- [ ] devnet-packages — devnet rule refusal with packages, pinned identities, wrong-identity refusal
- [ ] docs-point-at-spec — bundle.md and wallet.md link the published spec; identity setting, lines, exit statuses; help goldens
- [ ] pinned-release — cabal.project pins the cardano-ledger-rdf 0.5.1.0 tag
