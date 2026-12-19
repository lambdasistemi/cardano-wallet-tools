# Spec — 43 bundle signers accept base addresses

Issue: lambdasistemi/cardano-wallet-tools#43 (parent #45). Class: changes
behaviour (one refusal becomes an acceptance).

## Story

A treasury signer names their wallet in a bundle's `signers` by its own
address. Their wallet address is a mainnet base address (103 characters).
`cwt bundle check` must accept the bundle and cover the transaction's required
signer by that address's payment key hash, exactly as it does today for the
enterprise address of the same key (58 characters).

Observed at base 608e0f6:

- `addr1q8u9wlaatrm7hrp3z57jac5r3ha24qe9w0xax2jysxsvy762yxduv3dm849vlvh5jrefgcvl2ps0p5rsd6chf9vsxq7sm55htl`
  is refused: `field: the bundle's signers field is not a bech32 address: …`, exit 22.
- `addr1v8u9wlaatrm7hrp3z57jac5r3ha24qe9w0xax2jysxsvy7c9mln7q` (same payment
  key, enterprise form) is accepted.

Cause: the signer address reader decodes bech32 with the BIP-173 decoder,
which refuses any spelling over 90 characters.

## Requirements

- base-address-signer-accepted: a bundle whose `signers` holds a base address
  decodes and passes the offline checks.
- base-address-covers-its-key: the signers check covers a required signer by
  the payment key hash of a listed base address, the same hash the enterprise
  address of that key yields.
- malformed-signer-still-refused: a signer spelling that is not a valid bech32
  string (including a base-address-length spelling with a broken checksum) is
  refused as `BundleField "signers"`, unchanged wording.
- every-address-reader-lenient: every place in the repository that decodes a
  Cardano address from bech32 accepts spellings over 90 characters, or the PR
  names it with the reason it does not need to.

## Non-goals

- No change to the bundle format, its version, or its JSON keys.
- No change to which address kinds cover a signer (script-credential payment
  parts keep covering nothing).
- No change in other repositories.

## Success

A test that is red at 608e0f6 and green on the branch shows a base-address
signer accepted and covering its key; a control in the same suite shows a
checksum-broken spelling refused with the field refusal; CI green on the head.
