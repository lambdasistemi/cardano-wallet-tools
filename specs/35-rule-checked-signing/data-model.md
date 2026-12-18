# Data — 35

## Rule set file (JSON, signer-side)

| key | type | required | meaning |
|---|---|---|---|
| `version` | integer | yes | `1`; any other value refuses as unsupported |
| `shapes` | string | yes | directory of `*.shacl.ttl`; none found refuses (empty) |
| `evidence` | array of string | yes | subset of `resolved-inputs`, `overlay`, `typed-datums`; unknown or duplicate refuses; `[]` allowed |
| `overlay` | string | no | Turtle overlay of operator entities (tx-rdf-core rules Turtle subset); required when `evidence` has `overlay` |
| `blueprints` | array of `{script, file}` | no | `script`: 56 hex digits, a script hash; `file`: CIP-57 JSON; duplicate script refuses |

Any other key refuses, naming it. Relative paths resolve against the rule set
file's directory. Every refusal names the file it concerns.

## Compiled rule set (ledger, in memory)

Shapes (rules library), overlay entities, blueprint index (script hash,
blueprint, preamble title), evidence profile, and the rule set file path for
messages. Immutable for the invocation.

## Outcome of evaluating a bundle

- refused: evidence refusal (transaction identity, evidence name, script hash
  where relevant, reason), or a rules-library refusal (construct or bound), or
  one or more violations;
- accepted: per transaction, warnings and infos (possibly none) and the
  asset-flow lines.

A violation line names: transaction identity (hex), shape, focus node,
message. Severity order: Violation refuses; Warning and Info never refuse.

## Invariants

- the outcome depends only on the compiled rule set and the bundle's
  transaction bodies; bundle keys outside the v1 schema are never read;
- every transaction is evaluated before the outcome is decided.
