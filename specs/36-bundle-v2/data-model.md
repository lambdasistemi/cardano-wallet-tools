# Data — 36

## Bundle v2 (JSON)

Every v1 key, unchanged in meaning, plus:

| key | type | required | meaning |
|---|---|---|---|
| `version` | number | yes | `2` |
| `producers` | list | yes (may be empty) | the transactions that produced the referenced outputs not produced inside the bundle, in any order |

Each entry of `producers`:

| key | type | meaning |
|---|---|---|
| `identity` | 64 hex digits | the writer's statement of the producer's transaction id; proved by `producer-identity` |
| `envelope` | text envelope `{type, description, cborHex}` | the complete Conway transaction as its block holds it; `type` one of `Tx ConwayEra`, `Witnessed Tx ConwayEra`, `Unwitnessed Tx ConwayEra`; `description` free text |

A v2 bundle without `producers` is refused (`field`); a v1 bundle carrying
`producers` ignores it (unknown key, v1 rule). Unknown keys stay ignored.

## In memory (ledger)

- `Bundle` gains the producers: absent for v1, a list (possibly empty) for v2.
  The version written follows from it.
- A producer: recorded identity and envelope.
- Resolution of a valid v2 bundle: per signing target, per position
  (spending, collateral, reference), each reference mapped to its source
  (earlier target position, or producer identity) and to the resolved output
  (the body-committed output at that index).
- Resolution refusal: check name (spec `named-refusals`), the signing target
  identity, the reference, the position, the producer identity — whichever
  apply.

## Graph of a signing target (v2)

- the target emitted with every reference resolved (spending, collateral,
  reference inputs carry their resolved outputs);
- for each producer (or earlier target) that some reference of this target
  resolves against: its transaction id and, as outputs, exactly the referenced
  outputs with their index, address, value and body-committed datum or datum
  hash — nothing else from it;
- the overlay triples, as at #35.

Node identities use full transaction ids. A transaction id that appears as a
producer and as the target is impossible (refused `conflicting-producer`).

## Invariants

- the outcome depends only on the compiled rule set, the targets' bodies and
  the producers' bodies; producer witnesses, validity flag and auxiliary data
  never reach a graph or a decision;
- a producer's output enters a target's graph only if that target references
  it;
- every v1 bundle decodes to a `Bundle` without producers and re-encodes to
  version 1.
