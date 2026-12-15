# Spec: `wallet send`, a payment of ada and tokens (#29)

Class: **changes behaviour** (new library surface, new command). Topology:
OWNER (commit owner + persistent auditor), two slices.

## User stories

1. A person with a `cwt` vault on a network pays ada to an address with one
   command, sees what leaves the wallet, confirms, and gets the
   transaction id, without `cardano-cli` or a browser wallet.
2. The same person pays ada and a native token to two addresses at once;
   an output too small for its tokens is raised to the ledger minimum and
   shown raised next to what was asked.
3. A person whose key is held elsewhere gets a bundle v1 from `send` and
   completes it with `wallet sign` and `wallet submit` on another machine.
4. A Singular, ckeri or tip-board user runs `<program> wallet send` and
   gets the same command, because the tree is mounted unchanged.

## Requirements

### Slice 1: selection (library)

- **selection-covers-every-asset**: for every asset (ada and each token),
  the selected inputs hold at least the recipients' outputs plus, for ada,
  the fee and the change; otherwise the result is a named shortfall.
- **inputs-holding-requested-tokens-are-chosen**: an input carrying a
  requested token is eligible however little ada it holds; selection is
  not lovelace-only.
- **outputs-raised-to-minimum**: every recipient output carries at least
  the ledger minimum ada for that output; the raised amount is reported
  next to the requested one.
- **change-carries-its-minimum**: change holds every token left over and
  at least its own minimum ada. Leftover ada with no tokens that is below
  the change minimum, when no further input can lift it, is added to the
  fee and the reported fee says so; tokens are never dropped.
- **value-is-conserved**: inputs equal recipients plus change plus fee,
  for every asset.
- **fee-covers-the-signed-transaction**: the fee is at least the ledger
  minimum fee of the transaction as it will be submitted (with its key
  witness), computed by `cardano-ledger-api`.
- **shortfall-is-named**: insufficient ada names the amount missing,
  including what minimums and the fee added; insufficient tokens names
  each token and the amount missing; a requested token the wallet holds
  none of is refused as unknown, distinct from insufficient.
- **selection-is-deterministic**: the same wallet outputs, recipients and
  parameters give the same transaction.

### Slice 2: the command

- **send-command**: `send` is one command of the shared tree, the same in
  `cwt` and in a mount (desk decision, 2026-12-15):
  - one recipient per `--to 'ADDRESS AMOUNT ada [+ QTY POLICYHEX.ASSETNAMEHEX]...'`,
    repeated; ada with up to six decimals, `lovelace` also accepted as a
    unit; tokens in the `cardano-cli` value notation;
  - `--yes` skips the confirmation; without it and with no terminal,
    `send` refuses (it never hangs and never assumes yes);
  - `--bundle FILE` writes a bundle v1 and opens no vault; it requires
    `--from ADDRESS`, whose key hash is the bundle's signer. Without
    `--bundle`, the vault from the settings signs and submits and the
    transaction id is printed.
- **chain-reads-through-the-backend**: wallet outputs (by address) and
  protocol parameters come from the `ChainBackend` provider the host
  supplies; no other chain client. When the provider gives an empty
  cost-model list for a language (a network with no cost model for it,
  such as a Conway-born devnet without PlutusV2), the ledger values leave
  that language out of the cost-model map; they never build a zero-length
  model (desk decision, 2026-12-15).
- **network-agreement-for-send**: the settings' magic, the provider's
  served magic and every recipient address's network kind agree before
  anything is built; a difference is refused naming all of them; a
  provider that cannot establish its network means nothing is sent.
- **summary-before-signing**: before anything is signed or a bundle
  written, stderr shows each recipient's actual ada and tokens (raised
  amounts next to requested), the fee, the change and the total leaving
  the wallet; it asks to confirm unless skipped; with no terminal and no
  skip, it refuses. On the vault path the vault is opened first (its
  passphrase read once) to learn the wallet's address; a declined
  confirmation signs nothing.
- **vault-path-signs-and-submits**: with the vault, `send` signs and
  submits through the existing `sign` and `submit` paths and prints the
  transaction id; submit outcomes keep submit's statuses.
- **external-path-writes-a-bundle**: with the external signer, `send`
  writes a bundle v1 whose effect lines carry the same summary; `wallet
  sign` and `wallet submit` complete it.
- **send-refusals-documented**: `send`'s own refusals (insufficient ada or
  tokens, unknown token, network mismatch, declined or impossible
  confirmation, a malformed recipient) exit with one new status, 27, each
  named on stderr with its shortfall where there is one; once submitting,
  `submit`'s statuses (0, 10–15, 26) apply unchanged. 27 is in the help,
  `docs/wallet.md` and the tree's exit table.
- **help-docs-mount**: `send --help` with an example, help snapshots,
  `docs/wallet.md` regenerated, mount equality extended to `send`.
- **send-devnet-acceptance** (hosted job): on the devnet with a throwaway
  vault: ada to one address; ada plus a native token to two addresses;
  the insufficient-funds refusal; each through `cwt send` and through
  `wallet-host-example wallet send`; and the external path completed by
  `wallet sign` and `wallet submit`.

## Acceptance (issue #29, frozen)

1. On a devnet with a throwaway vault: ada to one address, ada plus a
   native token to two addresses, and the insufficient-funds refusal, each
   through `cwt send` and through the mounted tree in the test host.
2. The external-signer path writes a bundle that `wallet sign` and
   `wallet submit` complete on the devnet.
3. Help and the generated docs page include the command with an example.

## Non-goals

Metadata, staking and delegation, multi-signature, script outputs with
datums, sweep. Minting (a devnet token for the acceptance is test setup,
not a product command). cardano-tx-tools (#159). Preprod or real keys.
