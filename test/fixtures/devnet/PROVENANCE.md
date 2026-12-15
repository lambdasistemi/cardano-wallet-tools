# The development network's protocol parameters

`cli_protocol_params.json` is the body of `GET /api/v1/cli_protocol_params`
as the Koios-shaped facade of Singular's `devnet` (revision 6193aa6, network
magic 42) answered it, keys sorted by `jq -S -c .`, nothing else changed. A
network started in Conway serves no PlutusV2 cost model: `costModels` has
`PlutusV1` (166 costs) and `PlutusV3` (251 costs) only.
