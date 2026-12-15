# Data model (#29)

| abstraction | fields | invariants |
|---|---|---|
| asset value (core) | map from asset key to positive quantity; ada is one key | no zero entries; addition and comparison per asset |
| selection request (core) | candidates (reference, value), recipient values, output minimum function, fee function, change minimum function, strategy | candidates have distinct references |
| selection result (core) | chosen candidates, recipient outputs as sent (requested and raised ada), change value, fee, fee dust added | value-is-conserved; outputs-raised-to-minimum; change-carries-its-minimum |
| shortfall (core) | missing ada (and how much of it minimums and fee added), missing tokens with amounts, unknown tokens | at least one entry; unknown tokens disjoint from missing tokens |
| recipient (ledger) | ledger address, requested ada, requested tokens (policy id, asset name, quantity) | quantities positive |
| payment (ledger) | unsigned Conway body, summary | body balances under the protocol parameters it was built with |
| payment summary (ledger) | per recipient: address, requested ada, sent ada, tokens; fee; change; total leaving the wallet | total leaving = recipients + fee (change excluded) |
