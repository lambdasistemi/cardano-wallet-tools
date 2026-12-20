# Signer view fixtures

Recorded data, not a check. The specs read these files at run time.

## `treasury-bundle.json`, `internal-movement/`

Copies of the epic 45 fixtures: the version 2 bundle of mainnet
transaction `a9b369244d7cd1e2807db56e680d70fc508f0ecc81aec2a057b2600c3e5bdaf5`
(one transaction, 15 producers) and the Amaru treasury internal-movement
rule set package (`rule-set.json`, `overlay/treasury.ttl`, `rules/`,
`examples/`), byte for byte. The package is copied whole: its identity is
a digest of every file in it.

- `treasury-bundle.json` sha256
  `06a511e3cc323b3ef3d89b9e518eb9d7ede88d29c83839fa58a23a19c03d4b7b`.
- The overlay names the treasury scripts by payment script hash and
  declares its identifiers as blank nodes.

## `treasury-view.golden.txt`

The standard error of

    cwt sign treasury-bundle.json --signing-key-vault <a file> \
        --network-magic 764824073 --passphrase-fd 900 \
        --rules internal-movement

up to the refusal on the passphrase (status 25): what the signer reads
before any passphrase is asked. No key is read. The spec runs the same
command as a process and compares the whole of its standard error with
this file.

## `datum-view.golden.txt`

The standard error of `cwt sign` on a version 1 bundle of one transaction
the specs build with the ledger (`SignViewDatumSpec`: no file of the
bundle is recorded; the transaction is deterministic), under a rule set
package whose blueprint (`booking.cip57.json`, written for this repository
after the shape of a cardano-keri registration booking, see
`test/fixtures/rules/PROVENANCE.md`) types the datums at the script of its
first output. The outputs: a typed inline booking, an inline datum at a
script with no blueprint, a datum by hash that the witnesses carry, a datum
by hash that they do not, and a key output with no datum. The datum lines
were written by hand from the datums' values and the ledger's datum hashes
before the view printed them; the other lines are what the view printed
at the base commit.
