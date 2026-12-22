# Modules model (#47)

- **sign-tx command module** (new, `wallet/Cardano/Wallet/Tools/Wallet/Command/SignTx.hs`):
  owns the `sign-tx` options, the decision of `data-model.md`, and the run that
  loads the key, decodes stdin, decides, then signs or refuses. It takes the
  run currently in `Wallet.hs` (`signTransaction`). Depends on the signer
  loading of `Wallet/Signer.hs` and `Cli/Vault.hs`, the attach/body helpers of
  `lib/Cardano/Wallet/Tools/Sign`, and the ledger reading of required signers.
- **required signers of a transaction** (ledger sublibrary): reading the
  required signer key hashes of a transaction's body, the same reading
  `Ledger/Submit.hs` `neededKeys` makes from `reqSignerHashesTxBodyL`.
- **wallet tree** (`Wallet.hs`): `SignTx` carries the new options; the parser
  and examples of `sign-tx` change; status 21 and the refusal path stay.

Dependency direction is unchanged: wallet → ledger → lib.
