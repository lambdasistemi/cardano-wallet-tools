# Plan: `sign-tx` key guard (#47)

One bisect-safe slice, `sign-tx-key-guard`, delivered as one behaviour commit
(`feat!`) after the planning commit.

## Strategy

1. Read the two new flags into the `sign-tx` command (flag-only settings).
2. After the key is opened and the stdin transaction is decoded, take the
   key's hash and the body's required signers, and decide by the decision
   table in `spec.md` with one pure function. Only an allowed decision
   announces signing and makes a witness.
3. Refusals keep the existing status 21 and the existing refusal path of
   `runWallet` (one line on standard error, nothing on stdout).
4. Regenerate the help snapshot (`just help-snapshots`) and the wallet page
   (`just wallet-docs`) from the program; add the breaking-change note.

## Constraints

- No new input to `sign-tx` besides the two flags; it stays offline.
- No change to `cwt sign`, the bundle, witness or rule-set formats.
- Do not edit `flake.nix`, `flake.lock`, `.github/`, release-please files.
- The golden signed outputs stay byte-identical.

## Proof

Every decision-table row and requirement in `spec.md` has a test in the unit
suite (`nix run .#unit-tests`) that fails on `origin/main` and passes on the
branch, each beside a control in which the intended key still signs. Rows are
checked through the `cwt` command line (plaintext and vault) and the pure
decision; mount parity through `MountSpec`.

## Live boundary

`devnet/acceptance.sh` does not call `sign-tx`; the devnet job must still pass
unchanged.
