# Plan — 46 signer view

## Strategy

Extend the signer's view (`signerView`, what `cwt sign` prints before the
passphrase) with sections computed from the decoded transaction: metadata
(checked against the body's auxiliary data hash, lists of text joined, every
text through the terminal-safe filter), required signers, validity interval,
reference inputs, collateral (inputs, total, return) and redeemers (purpose,
target, generic data, execution units). Address and credential rows are named
from the rule set's overlay by the kind and bytes of the identifier an entity
declares (works whether the overlay writes identifiers as blank nodes or
IRIs; the fixture uses blank nodes). Input, collateral and reference rows take
their address and value from the bundle's resolution; an unresolved one says
so.

The asset-flow block from cardano-ledger-rdf is kept as it is.

## Fixtures

The treasury bundle and package (epic-45 fixtures: `bundle.json`,
`internal-movement/`) enter `test/fixtures/` with a PROVENANCE note. A
synthetic overlay or bundle supplies the positive cases the treasury data has
not (a named collateral and reference address, a named required signer,
mismatched metadata).

## Live boundaries

The view is printed by the `cwt` process before the passphrase; the golden is
taken from that process with a vault that is never opened (status 25 at the
passphrase). Hosted jobs: `CI build` (unit suite), `Devnet acceptance`.

## Slices

One bisect-safe behaviour slice, `signer-view`, OWNER topology: commit owner
plus persistent auditor, one final commit on the branch. Docs
(`docs/bundle.md`, the view paragraph) change in the same slice.
