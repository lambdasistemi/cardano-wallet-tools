# 35 — cwt sign and cwt bundle check refuse transactions that break the signer's rules

Issue: lambdasistemi/cardano-wallet-tools#35. Parent epic #34; its invariants
2, 3, 6, 7, 8, 9, 10, 11 apply. Class: changes behaviour (OWNER).

## User story

As a signer, I run `cwt sign bundle.json` with my application's rule set
configured; when a transaction breaks a rule, or the bundle lacks the evidence
a rule needs, I see the reason and no witness is written; otherwise I see the
asset-flow view of each transaction before signing.

Command-recovery: `cwt sign`, `cwt bundle check`.

## Requirements

- **rule-set-setting** — one new setting names the signer's rule set file:
  option `--rules FILE`, environment `CWT_RULES` (the mount's own prefix in a
  mounted tree), config key `rules`. Read for `sign` and `bundle check` only,
  loaded once per invocation. Absent means no rule set.
- **rule-set-file** — the rule set file is the JSON document of
  data-model.md: shapes directory, optional overlay (Turtle), optional
  blueprints, required evidence profile. Paths inside it resolve against the
  file's own directory.
- **fail-closed-rule-set** (epic 2) — a configured rule set that is missing,
  unreadable, malformed, empty (no `*.shacl.ttl`), carries an unknown key,
  version or evidence name, or uses a construct outside the supported subset
  refuses, naming the file and the construct. Nothing is skipped.
- **fail-closed-evidence** (epic 3) — `resolved-inputs` in the profile refuses
  every version 1 bundle, naming `resolved-inputs`. `overlay` in the profile
  without an overlay file refuses at load. With `typed-datums`, a datum on an
  output locked by a configured script (a script hash named by a blueprint
  entry or by an overlay entity) refuses when no blueprint is registered for
  that hash, when the blueprint fails to decode it, or when the output names a
  datum hash the transaction does not carry; the refusal names the
  transaction, the script hash and the reason.
- **rules-from-signer-only** (epic 6) — nothing in a bundle selects, adds or
  changes rules or profile. A bundle carrying rule-like keys (`rules`,
  `shapes`, `profile`, `evidence`, `overlay`, `blueprints`) decodes and checks
  exactly as the same bundle without them; `docs/bundle.md` says so.
- **all-before-any** (epic 8) — refusal order: rule set load → the bundle's own
  offline checks → evidence → rules for every transaction → only then the
  signer is resolved and opened. A `sh:Violation` in any transaction refuses
  the whole bundle; no witness file is written; no passphrase is asked; no key
  file and no vault file is read. Every violation of every transaction is
  reported, each naming the transaction identity, the shape, the focus node
  and the rule's message. Warnings and infos are shown on standard error and
  do not refuse.
- **bounded** (epic 9) — graph bytes, parser depth, results and evaluation work
  are bounded by the rules library's limits; exhausting one refuses, naming
  the bound.
- **offline** (epic 7) — no network call with or without rules, success and
  error paths, shown by tests running with network access denied.
- **core-only** (epic 10) — the wallet links `tx-rdf-core` and `tx-rdf-rules`
  from the pinned `cardano-ledger-rdf` source; never its main library; no YAML
  library enters the closure.
- **opt-in-compatible** (epic 11) — with no rule set configured, every v0.2.0
  exit code and refusal of `sign` and `bundle check` is unchanged. The `sign`
  view shows the asset-flow view of each transaction in place of the
  "builder claims" lines; when the view cannot be rendered without a rule set,
  one line says so and signing proceeds. `bundle check` standard output on
  success is unchanged.
- **same-mounted** — the mounted command tree (wallet-host-example) accepts the
  setting and refuses or signs exactly as standalone `cwt`.
- **docs** — `docs/wallet.md` and the help snapshots regenerated; `docs/bundle.md`
  gains a "Rules" section (rule set file, evidence names, refusal order,
  bundles cannot carry rules, offline).

## Refusal semantics

| case | `sign` | `bundle check` |
|---|---|---|
| rule set refused | exit 25, no witness, nothing opened | exit 22 |
| evidence refused | exit 25, no witness, nothing opened | exit 22 |
| violation | exit 25, no witness, nothing opened | exit 22, same lines |
| warning / info only | signs; lines on stderr | exit 0; lines on stderr |
| no rule set | v0.2.0 behaviour | v0.2.0 behaviour |

## Acceptance (issue #35 checkboxes)

1. **last-tx-violation-refused** — a bundle whose last transaction breaks a
   body-level fixture rule is refused by `cwt sign` with the rule's message; no
   witness file exists for any transaction; on the vault and the plain-key path.
2. **nothing-opened-on-refusal** — no passphrase is asked and no key file is read
   when rules or evidence refuse.
3. **bundle-check-same-violation** — `cwt bundle check` reports the same violation
   and exits non-zero.
4. **resolved-inputs-refuses-v1** — a profile requiring `resolved-inputs` refuses a
   v1 bundle by name.
5. **typed-datums-refusal** — a datum at a configured script whose blueprint is
   missing or fails to decode refuses when the profile requires `typed-datums`.
6. **rule-set-refusals-named** — an empty, unreadable, malformed or unsupported
   rule set refuses, naming the file and construct.
7. **no-rule-set-unchanged** — with no rule set configured, existing exit codes and
   refusals are unchanged (current tests still pass).
8. **bundle-cannot-carry-rules** — a bundle cannot supply or change rules or profile
   (fixture with rule-like keys is ignored and documented).
9. **network-denied** — runs with network access denied, success and error paths.
10. **mounted-same** — the mounted command tree behaves the same as standalone `cwt`.
11. **docs-regenerated** — `docs/wallet.md` regenerated; `docs/bundle.md` gains the
    rules section.

## Non-goals

Input resolution and bundle v2 (#36); rule checks in `cwt send`; hosts shipping
rule files; YAML overlays; changes to `submit`'s display.
