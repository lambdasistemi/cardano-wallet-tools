# Tasks — 36

## Slice bundle-v2

- [x] v2-codec — `producers` key, version follows producers, v1 unchanged, round-trip
- [x] required-references — spending, collateral, reference positions from decoded bodies
- [x] resolution-refusals — the nine named checks, fixtures each, in `bundle check`
- [x] original-bytes-identity — body hash on carried bytes; Conway-only producers
- [x] evidence-graph — resolved inputs + referenced-output evidence, full ids, producers never targets
- [x] resolved-inputs-satisfied — profile satisfied by v2; typed-datums over evidence outputs
- [x] self-swap — upstream shape and blueprint; fires, passes, v1 refused
- [x] asset-flow-input-rows — sign view and asset-flow lines show input rows
- [x] send-writes-v2 — producers through the backend; v1 fallback with a line; devnet assertions
- [x] bundle-v2-docs — docs/bundle.md v2, resolution, "does not prove"; help and wallet docs regenerated

## Slice devnet-rule-refusal

- [ ] devnet-rule-refusal — devnet: the send bundle refused by an input-value rule (check 22, sign 25, no witness, vault unopened); conforming control passes and signs
