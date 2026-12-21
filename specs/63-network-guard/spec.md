# 63 — A bundle's declared network must agree with its addresses

Issue: lambdasistemi/cardano-wallet-tools#63. Parent: #95.
Class: changes behaviour (new refusals in the offline checks, a new
setting on `bundle check`).

## Story

An operator signs on the network the bundle declares. Today the
declaration (`networkMagic`) is trusted: a mainnet transaction relabelled
`networkMagic: 1` passes `bundle check`, and `sign --network-magic 1`
shows its view and opens the vault. The operator believes they sign on
preprod and signs a transaction valid on mainnet.

Reproduced at 5581803 with the archived treasury disburse bundle
(mainnet, v2, 3 signers): `jq '.networkMagic=1'` then `cwt bundle check`
prints `ok: transactions=1 signers=3 networkMagic=1`, exit 0;
`cwt bundle check FILE --network-magic 1` prints
`Unrecognised args: --network-magic 1`, exit 1.

## Requirements

- **transaction-addresses-agree** — the offline checks refuse a bundle
  when an address of one of its transactions names the other kind of
  network than the declared magic: every output, the collateral return,
  every withdrawal's reward account, and in a version 2 bundle every
  resolved input (spending, collateral, reference) read from its
  producer. The body's own network field, when set, is held to the same
  rule. Both directions: a test magic with a mainnet address, the
  mainnet magic with a test address.
- **signer-addresses-agree** — the offline checks refuse a bundle when a
  signer address names the other kind of network. Signer and transaction
  mismatches are distinct refusals, reported separately.
- **refusal-names-both-networks** — each refusal names the address, where
  it sits (transaction identity and position, or the signers list), the
  declared magic and its kind, and the kind of the address; it says that
  an address tells mainnet from a test network only, not one test network
  from another.
- **one-shared-check** — the guard lives in the shared offline checks, so
  `bundle check`, `sign`, `submit` and `send` refuse through the same
  path.
- **sign-refuses-before-the-vault** — `sign` refuses before any key
  source is opened (no passphrase read, no vault read) and writes no
  witness.
- **send-does-not-downgrade** — `send` refuses a candidate version 2
  bundle refused for a network mismatch; it does not fall back to
  version 1.
- **check-takes-network-magic** — `bundle check` accepts
  `--network-magic N` (and its environment variable and configuration
  key, as `sign` does); a bundle declaring another magic is refused with
  the same words as `sign`.
- **provider-check-stays** — `submit` keeps asking the provider which
  network it serves; "the provider cannot establish its network" stays
  distinct from "the provider serves another network".
- **statuses-unchanged** — `bundle check` refusal 22, `sign` refusal 25,
  `submit` refusal 10, `send` refusal 27, usage error 1.
- **consistent-bundles-pass** — controls: consistent version 1 and
  version 2 bundles on mainnet and on a test network still pass every
  command that reads them.

## Out of scope

Telling one test network from another by address (impossible: the header
carries one bit). Any change to the bundle format. Fee, script or
provider-side checks beyond what `submit` does today.
