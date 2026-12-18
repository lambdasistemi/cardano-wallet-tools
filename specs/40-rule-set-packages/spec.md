# 40 — cwt reads rule set packages through the shared loader

Issue: lambdasistemi/cardano-wallet-tools#40. Parent epic
lambdasistemi/cardano-ledger-rdf#105; its invariants 1–7 bind this ticket.
Class: changes behaviour (OWNER).

The format is specified in cardano-ledger-rdf `docs/rule-set-package.md`
(published at
https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/). The
loader is `Cardano.Tx.RuleSet` (`tx-rdf-core`) reading through
`Cardano.Tx.Package.Tree` (`tx-rdf-rules`).

## User story

As an offline signer, I point `cwt` at the rule set package a publisher gave
me, pin the identity the publisher announced, and `cwt` refuses before any key
is opened if the package on disk is not that one. `cwt bundle check` tells me
which package (name, version, identity, vocabulary) it checked against, and
`cwt sign` shows me the identity it used.

Command-recovery: `cwt bundle check`, `cwt sign`.

## Requirements

- **package-setting** — `--rules DIR`, `CWT_RULES` (in a mounted command
  tree, the mount's own prefix, as today) and the configuration key `rules`
  name a package directory. Without one, no rule applies (unchanged).
- **one-loader** (epic 1) — the package is read only by
  `Cardano.Tx.RuleSet.loadRuleSetPackage`. The wallet's own manifest reader
  and compiler of rule set files (`Cardano.Wallet.Tools.Wallet.RuleSet`, and
  in `Cardano.Wallet.Tools.Ledger.Rules` the manifest type, its parser, the
  source record, the rule set compiler, the overlay compiler and the byte
  limit) are removed in this change. No code path of the wallet parses a rule
  set manifest, walks a package directory, or compiles shapes, overlay or
  blueprints of a rule set on its own.
- **old-file-refused** — `--rules` naming a version 1 wallet rule set file
  (`rules.json`) or its directory is refused by the loader with its own reason
  (not a directory / missing `rule-set.json` / malformed manifest); nothing
  falls back to the old reader.
- **identity-setting** — a new setting pins the package identity:
  `--rules-identity IDENTITY`, `CWT_RULES_IDENTITY` (mount prefix as for
  `CWT_RULES`), configuration key `rules-identity`. The value is the text
  form `sha256:<64 lowercase hex>` (`parsePackageIdentity`); a value that does
  not parse is a usage refusal naming the setting. Setting it without a
  package is a usage refusal.
- **identity-pin** (epic 3, 6) — with the identity set, the loader is called
  with it; a package whose identity differs is refused before the bundle's
  signer is resolved or any key, vault or passphrase is opened or read, with
  one line naming the pinned and the found identity. `cwt sign` exits 25,
  `cwt bundle check` exits 22.
- **identity-shown** — `cwt sign`'s review (standard error, before the
  signer is opened) carries one line with the package name, version and
  identity it used, whether or not the identity was pinned.
- **check-names-package** — `cwt bundle check` with a package prints one line
  with the package name, version, identity and the vocabulary IRI and
  version it checked against, on every run where the package loaded (pass
  and rule refusal), on the channel of its existing report.
- **refusals-reach-user** (epic 5) — every `RefusalReason` the loader
  defines, when it refuses the configured package, ends `bundle check` with
  22 and `sign` with 25 (no key read, no witness written), with one line
  holding the package directory and `renderPackageRefusal`'s file and reason.
  Nothing is skipped or partially loaded.
- **evaluation-unchanged** — a bundle judged under a package gives the same
  verdicts, findings lines, evidence refusals, typed-datum refusals and
  asset-flow names as the same rules, overlay, blueprints and evidence gave
  under the old rule set file at base 3e1fda1. The graph of each transaction
  is judged with `validateWithPackage` (the overlay join is the library's).
- **rules-not-in-bundle** (epic 6) — unchanged: bundle keys never select or
  change rules or the identity.
- **examples-not-run** — `cwt` does not run the package's examples; checking
  them is the publisher's step (`cq-rdf rules check`). `docs/bundle.md` says
  so.
- **fixtures-are-packages** — every rule set fixture of the unit suite and of
  the devnet acceptance is a version 1 package that the loader accepts and
  whose examples hold (`checkPackageExamples` / `examplesHold`), asserted by
  the unit suite for every package under the fixtures tree (quantified over
  the directory, not listed).
- **devnet-packages** — the devnet acceptance's rule-refusal step uses
  packages: the violating package refuses (check 22, sign 25, no witness,
  passphrase unread) with its identity pinned; the conforming package with
  its identity pinned signs; the conforming package under a wrong pinned
  identity is refused by `sign` with 25 naming both identities, passphrase
  unread, no witness.
- **docs-point-at-spec** — `docs/bundle.md` and `docs/wallet.md` describe the
  rule set as a package and link the published specification instead of
  describing a private format; they state the identity setting, the lines
  `bundle check` and `sign` print, that examples are not run, and the exit
  statuses (22, 25) of a package refusal and an identity mismatch. Help
  goldens are regenerated.
- **pinned-release** — `cabal.project` pins cardano-ledger-rdf to the tag of
  release 0.5.1.0 (`tx-rdf-core`, `tx-rdf-rules` subdirs only) on the final
  head.

## Rejection behaviour

| case | `bundle check` | `sign` |
|---|---|---|
| any loader refusal of the package | 22, one line: directory + file + reason | 25, same line, no key read, no witness |
| identity mismatch | 22, names pinned and found | 25, names pinned and found, before any key |
| `--rules-identity` without `--rules`, or unparsable | usage refusal | usage refusal |

## Out of scope

Changes to cardano-ledger-rdf; running examples in `cwt`; fee/budget checks;
new rule semantics; fetching packages over a network; reading archives.
