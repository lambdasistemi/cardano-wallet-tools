# Plan — 43 base-address signers

## Strategy

Decode signer addresses with the bech32 decoder that has no length limit (the
one `Recipient` already uses), keeping checksum verification and the existing
field refusal. Re-check every other bech32 decode of a Cardano address in
`ledger/`, `lib/`, `wallet/`, `app/`: at base only the bundle signer reader is
strict; `Recipient` and the vault payload reader are already lenient.

Test support that spells addresses must be able to spell a base address
(the BIP-173 encoder refuses over 90 characters as well).

## Live boundaries

None new. The reader is pure; the hosted jobs `CI build` (unit suite) and
`Devnet acceptance` carry it.

## Slices

One bisect-safe behaviour slice, `base-address-signers`, OWNER topology:
commit owner plus persistent auditor, one final commit on the branch.
