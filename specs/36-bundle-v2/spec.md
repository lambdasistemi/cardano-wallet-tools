# 36 — Bundle v2 carries the transactions that produced the inputs

Issue: lambdasistemi/cardano-wallet-tools#36. Parent epic #34; its invariants
3, 6, 7, 8, 11, 12 apply. Stacked on #35 (PR #37). Class: changes behaviour
(OWNER).

## User story

As an offline signer, I sign a bundle v2 against a rule set that needs inputs
— the self-swap rule joins each input to the output of its producing
transaction — and the rule is evaluated on the real input addresses and
values, with no network.

Command-recovery: `cwt bundle check`, `cwt sign`, `cwt send --bundle`,
`cwt submit`.

## Terms

- **signing target** — a transaction listed under `transactions`.
- **producer** — a transaction carried under `producers`: evidence only.
- **reference** — one out-reference (`txid#index`) named by a signing
  target's body, in one of three positions: spending input, collateral input,
  reference input.

## Requirements

- **v2-format** — a version 2 bundle is a version 1 bundle plus the key
  `producers` (data-model.md). `version` 2 is read; 1 is still read; any other
  version is refused as today. A v1 bundle is decoded, checked, signed and
  submitted exactly as at #35's head.
- **required-references** — the references a v2 bundle must resolve are
  derived from the decoded bodies of its signing targets, each position listed
  separately: spending inputs, collateral inputs, reference inputs. Nothing
  the bundle states about its own inputs is read.
- **exactly-one-resolution** — every reference resolves against exactly one
  source: an earlier signing target of the bundle, or exactly one carried
  producer. Resolution is part of the offline checks of every v2 bundle, with
  or without a rule set.
- **named-refusals** — each failure below refuses the bundle in
  `cwt bundle check` (and `cwt sign`, `cwt submit`) with one line starting
  with its check name and a colon, naming the transaction, the reference and
  the position (spending, collateral, reference) where one applies:

  | check name | refuses when |
  |---|---|
  | `producer-envelope` | a producer's envelope is not a text envelope of a complete Conway transaction |
  | `producer-identity` | a producer's recorded `identity` is not `blake2b-256` of its body's original bytes (wrong hash) |
  | `duplicate-producer` | the same producer is carried twice (identical entries) |
  | `conflicting-producer` | two producer entries record one identity with different bytes, or a producer's identity is also a signing target's identity |
  | `missing-producer` | a reference whose transaction is neither an earlier signing target nor a carried producer |
  | `forward-dependency` | a reference to a signing target at the same or a later position |
  | `output-index` | a reference whose index is not an output of its resolved transaction |
  | `collateral-return` | a reference to the collateral-return position of a producer (index = number of outputs, the producer carries a collateral return) |
  | `extraneous-producer` | a carried producer that no reference resolves against |

  Every failed check is reported (as v1 reports all its failed checks), in
  the order of the table, then bundle order.
- **body-hash-identity** (epic 12) — identity is checked on the original
  encoded bytes: `blake2b-256(body bytes as carried) == txid` of the
  referencing input. A producer whose body is encoded non-canonically and
  whose recorded identity is the hash of those bytes is accepted.
- **supported-era** — producers must decode as complete Conway transactions;
  anything else refuses as `producer-envelope`. `docs/bundle.md` states that
  Conway is the only supported producer era.
- **body-committed-only** (epic 12) — from a producer only body-committed
  outputs enter a signing target's graph: no witness, no validity flag, no
  auxiliary data, no input, fee, mint, certificate or other body field of the
  producer. A producer is never a signing target: it is not signed, not
  submitted, not shown as a transaction to sign. Producer evidence carries no
  `rdf:type` of the transaction class, so a shape targeting the class
  `cardano:Transaction` never focuses it. A shape targeting by predicate (for
  example `sh:targetSubjectsOf cardano:hasOutput`) can focus it; every rule
  result whose focus node is producer evidence is reported as such — the line
  names the producing transaction id and says "focus is producer evidence, not
  a signing target" — and no result is dropped or filtered (epic invariant 2).
  (Amended 2026-12-17, project-owner answer A-001.)
- **referenced-only** — only outputs that the signing target actually
  references (by txid and index) enter its graph; an unreferenced output of a
  carried producer, or of an earlier signing target, cannot satisfy or trigger
  a rule join in that target's graph.
- **full-identities** (epic child 2) — every graph that holds a signing target
  and evidence uses full transaction ids for transaction and positional nodes,
  so evidence and targets cannot collide.
- **resolved-inputs-evidence** (epic 3) — the `resolved-inputs` profile is
  satisfied by a v2 bundle that passes resolution; a v1 bundle against it is
  refused as at #35. Spending, collateral and reference inputs all carry their
  resolved outputs into the graph.
- **typed-datums-on-evidence** (epic 3, 12) — with `typed-datums`, a resolved
  output at a configured script that enters a graph is subject to the same
  typed-datums refusal as the target's own outputs; a datum value that only a
  producer's witness set carries is not body-committed and is not used.
- **self-swap** — with the upstream self-swap shape and the Sundae order
  blueprint in a rule set (profile `resolved-inputs`, `typed-datums`), a v2
  bundle whose swap order spends a treasury-script output and pays away from
  the treasury script is refused by the rule (`cwt bundle check` exit 22,
  `cwt sign` exit 25, no witness); the conforming one passes and signs; v1 of
  the same transactions is refused for missing input evidence.
- **asset-flow-inputs** — for a v2 bundle the signer view and the asset-flow
  lines show the upstream asset-flow input rows: for each spending input, one
  row per asset it holds (ada and each token), each carrying the input's
  reference, address and quantity, trust `resolved`; no row repeated, no
  quantity lost; with or without a rule set. (Amended 2026-12-17, A-001.)
- **byron-referenced-output** — a referenced output (spending, collateral or
  reference) at a Byron address cannot enter a rule graph. With a rule set
  whose profile has `resolved-inputs` it refuses the bundle before any key is
  opened, naming the reference and "Byron address: cannot enter the rule
  graph". With no rule set the view keeps upstream's rows and prints, for each
  such input, one line naming the reference, its Byron address and its
  quantities taken from the resolution; signing proceeds. A Byron address in
  an unreferenced position of a producer (output or collateral return) never
  changes the outcome. No refusal comes from an upstream `error`: the wallet
  detects Byron before emission. docs/bundle.md states both cases.
  (Amended 2026-12-17, project-owner answer A-002.)
- **v2-writer** — the `ledger` library encodes a v2 bundle when given
  producers, and v1 when not; decode ∘ encode is identity for both.
- **send-writes-v2** — `cwt send --bundle` (and the mounted tree's `send`)
  writes a v2 bundle carrying the producers of every reference of the
  transaction, read through the chain backend's transactions read
  (`providerTransactions`, body bytes as the block holds them). When that read
  cannot return every producer, send writes v1 as before and says so in one
  line on standard error naming the reason. The `--bundle` help says what it
  writes.
- **offline** (epic 7) — `cwt sign` and `cwt bundle check` on v2 bundles make
  no network call, success and error paths, tests run with network denied.
- **rules-from-signer-only** (epic 6) — `producers` adds evidence only; no
  bundle key selects or changes a rule or the profile.
- **all-before-any** (epic 8) — resolution refusals come before the signer is
  resolved or opened; no witness is written on any refusal.
- **opt-in-compatible** (epic 11) — every existing v1 test and fixture passes
  unchanged; with no rule set configured, a v1 bundle's exit codes and lines
  are unchanged.
- **docs** — `docs/bundle.md` specifies v2 (the `producers` key, the
  resolution protocol, the check names, the supported era, collateral-return
  handling) and states what offline resolution does not prove: chain
  inclusion, successful execution, current unspent status, network
  membership. It also states that a shape targeting by predicate sees producer
  evidence and must anchor on the transaction class to restrict itself to
  signing targets. Help snapshots and generated wallet docs are regenerated.

## Acceptance (named; each proved by a process-level test unless stated)

| name | observable |
|---|---|
| self-swap-fires | v2 fixture, order pays away from the treasury: bundle check exit 22 and sign exit 25 with the shape's message; no witness file |
| self-swap-passes | v2 fixture, order pays back to the treasury: bundle check exit 0, sign writes the witness |
| self-swap-v1-refused | v1 of the same transactions with the same rule set: refusal names `resolved-inputs` |
| resolution-refusals-named | one fixture per check of `named-refusals`, each refused by `cwt bundle check` with exactly its check name; the three positions each covered by at least one `missing-producer` fixture |
| original-bytes-identity | a non-canonically encoded producer with the hash of its original bytes is accepted; the same body re-encoded with the old identity is refused `producer-identity` |
| unreferenced-output-inert | a fixture where an unreferenced output of a carried producer would satisfy a rule join if it entered the graph; the outcome shows it did not |
| producer-not-a-target | a shape targeting the class `cardano:Transaction` that would fire on a producer (its witnesses, validity flag or a body field other than referenced outputs) does not fire; a predicate-targeted shape whose focus is producer evidence is reported with the producing transaction id and the producer-evidence label, and the command refuses; the producer is not signed |
| asset-flow-input-rows | sign view of a v2 fixture with a multi-asset spending input shows exactly the upstream row set: one row per asset per spending input with reference, address and quantity, trust `resolved`, none repeated |
| byron-referenced-output | on `cwt sign` and `cwt bundle check`: with a `resolved-inputs` rule set, a referenced Byron spending output and a referenced Byron reference input each refuse naming the reference; with no rule set, the view line names reference, Byron address and quantities and signing proceeds; a Byron collateral return at an unreferenced position of a producer changes nothing |
| v1-unchanged | all v1 fixtures and tests pass unchanged with no rule set needing inputs |
| v2-roundtrip | encode/decode identity for v1 and v2 (property) |
| send-writes-v2 | devnet: `cwt send --bundle` writes `version` 2 with producers; `cwt bundle check`, `cwt sign`, `cwt submit` complete it (hosted Devnet acceptance) |
| devnet-rule-refusal | devnet (hosted Devnet acceptance), on the version 2 bundle `cwt send --bundle` writes: with a rule set (fixture under `test/fixtures/rules`) whose profile requires `resolved-inputs` and whose shape reads the spending inputs' resolved values through the producer join, so that the bundle violates it, `cwt bundle check` exits 22 and `cwt sign` exits 25, each naming the shape; no witness file is written and the vault is never opened (no passphrase read, no out file); control in the same run: the same bundle with a conforming rule set passes `cwt bundle check` and `cwt sign` writes the witness. (Added 2026-12-18, project-owner NOTE-003.) |
| docs-v2 | DocsSpec/HelpSpec green; `docs/bundle.md` has the v2 and resolution sections and the "does not prove" list |
