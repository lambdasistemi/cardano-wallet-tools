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

## `scripts-bundle.json`, `scripts-view.golden.txt`

`scripts-bundle.json` is a version 1 bundle of one transaction built by the
ledger with `Support.SignViewScripts.scriptsTransaction`: an output with a
Plutus V2 reference script, an output with a Plutus V3 one, a collateral
return with a native one, two scripts in the witness set (Plutus V1 and
native), four certificates (a registration and a deregistration with
their deposit and refund, a delegation to a pool, a pool retirement) and
two withdrawals. It is synthetic: no recorded chain transaction carries all
of these, and the cardano-keri registry deploy transactions are built at
test time by its own suite and are not recorded as data there. It was
written once with

    Data.ByteString.Lazy.writeFile scriptsBundleFile
        (Data.Aeson.encode scriptsBundleValue <> "\n")

and the spec checks that the file decodes to what the producer writes.

`scripts-view.golden.txt` is the standard error of

    cwt sign scripts-bundle.json --signing-key-vault <a file> \
        --network-magic 42 --passphrase-fd 900

up to the refusal on the passphrase (status 25). Every line of the new
sections in it is written from the producers of `Support.SignViewScripts`
(the ledger's script hash and size, the bech32 spelling of the reward
accounts), not copied from the output of the program.

## `treasury-view.golden.txt`, sections of scripts, certificates and withdrawals

The golden of the treasury transaction gained exactly four lines, after
`reference inputs` and before `redeemers`: `certificates: none`, the one
withdrawal the transaction carries (the stake script account the redeemer
points at, zero lovelace) and `witness scripts: none`. The transaction has
no certificate, no witness-set script and no output with a reference
script; every other line is as it was.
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

## The pin of cardano-ledger-rdf (`LedgerPinSpec`)

Until the move recorded below, `cabal.project` pinned the library at the commit of its tag `v0.6.2.0`:
`cdd5808da2af25b20fb96d69fdf3a06cc5246955`, from
`git rev-parse 'v0.6.2.0^{commit}'` in the library's repository, and
`git ls-remote` of its origin names the same commit for `v0.6.2.0^{}`. The
`--sha256` is the base32 hash `nix-prefetch-git` gives for that commit; the
same command gives `195qkrflbg47q54fpyaxgbjqqa57vxsp0rv8gycn6pwr4zhmj0ac` for
the pin of v0.6.0.0, the value the file held before, so the method is the one
the file uses.

## The donation specs (`SignViewDonationSpec`)

No file is recorded: every transaction is built in the spec with the ledger.
The refutation of a suspension in `donation-copy-differs` has the shape of the
one cardano-keri builds (`offchain/e2e/E2E/Registry/Suspension.hs`,
`expectRefuted`: the checkpoint spent is conserved between the successor, the
refuter and the treasury donation). It is not a recorded bundle, because
cardano-keri builds that transaction on a development network when its spec
runs and records none. The donations, 13.2 and 23.2 ada, are the issue's.

## The pin moved to v0.6.4.0 (`LedgerPinSpec`)

`cabal.project` pins the library at the commit of its tag `v0.6.4.0`:
`79becfa5c3385863cc00aed7239a7ec1b0df3d77`, from
`git rev-parse 'v0.6.4.0^{commit}'` in the library's repository, and
`git ls-remote` of its origin names the same commit for `v0.6.4.0^{}`. The
`--sha256` is `1z3nqsh6sim6155zi0825rwcipz6fvhw4hr824l69pj3n5rn2vya`, from
`nix-prefetch-git` for that commit; the same command gives
`069wh16ly0qpbwcsl14ya4ibbwmdr88ni08vpva25k57pbghgbv3` for the commit of
`v0.6.3.0`, the value the file held before, so the method is the one the file
uses. The text of the project file is a lead; the proof that the library moved
is the rule of `packages/register-advance` firing on its violating examples,
which needs the redeemer link `cardano:redeemerFor` that v0.6.2.0 lacks.

## `treasury-view.golden.txt`, redeemer lines

The ten spend redeemer lines gained ` (network_compliance treasury)` after the
input reference: the label the same golden gives the row of that input, which
the rule set's overlay declares for the payment script of its address. The
reward line is unchanged: the withdrawal row has no label.

## The redeemer specs (`SignViewRedeemerSpec`)

No file of the transactions is recorded: every transaction is built in the spec
with the ledger, two items of each purpose with scripts that differ, and the
package is written at run time. The checkpoint advance is the recorded hex of
`test/fixtures/rules/packages/register-advance` (see
`test/fixtures/rules/PROVENANCE.md`): `keep-pays-the-payee` (`Advance 1 Keep 0`),
`deposit-needs-no-payee` and `convict-is-not-an-advance`, spending the output of
`producers/register-output.hex`. The expected typed text is derived from the
plutus data of the decoded transaction and the titles of the blueprint file.

## The views recorded for the redeemer lines

`redeemers-no-rules.golden.txt` and `redeemers-none-under-rules.golden.txt` were first
the view of the transaction `SignViewRedeemerSpec` builds, written by the
library at commit `0fe51d0`, before the redeemer lines changed (`ledger/`,
`wallet/` and `app/` are unchanged between that commit and the one that adds the
files). The first has the twelve redeemers the spec drives, under no rule set;
the second the same transaction without redeemers, under a package that names
and types, with the producers of its inputs in the bundle. Each is compared in
full, line by line and in order. The redeemers of the spec are of three fields
of integer, integer and bytes, with a blueprint written for each of the six
purposes at run time (`redeemer-<purpose>.cip57.json` in a temporary directory,
titles `<purpose>_payee`, `<purpose>_bond`, `<purpose>_memo`), so a redeemer
decoded by the blueprint of another purpose shows other names.

## The pin moved to v0.6.6.0 (`LedgerPinSpec`)

`cabal.project` pins the library at the commit of its tag `v0.6.6.0`:
`85015fccf0ebd20bbc3c9a528dd904a874ebb79f`, from
`git ls-remote` of its origin, which names the same commit for `v0.6.6.0^{}`.
The `--sha256` is `0fcl75bphcj36l19n5vrg125jwjfxzn4s8y1kd1cmakp96dcgsr5`, from
`nix-prefetch-git` for that commit; the same command gives
`1z3nqsh6sim6155zi0825rwcipz6fvhw4hr824l69pj3n5rn2vya` for the commit of
`v0.6.4.0`, the value the file held before, so the method is the one the file
uses.

## The goldens that gained deposit and refund rows

Three goldens changed with the move to v0.6.6.0, whose asset-flow view
(cardano-ledger-rdf #134) has a `deposit` row for each deposit a transaction
pays and a `refund` row for each it takes back. Each is the earlier output plus
those rows, and nothing else:

| golden | blob before | blob now | rows added |
|---|---|---|---|
| `redeemers-no-rules.golden.txt` | `828e842` | `378c344` | two `deposit` rows of `Proposal` (1000241 and 1000242 lovelace) and one `refund` row of `UnRegDeposit` (2000000), after the `fee` row and the `withdrawal` row |
| `redeemers-none-under-rules.golden.txt` | `1766988` | `384a707` | the same three rows |
| `scripts-view.golden.txt` | `fbc3fda` | `d0eb47b` | one `deposit` row of `RegDeposit` and one `refund` row of `UnRegDeposit`, 2000000 each |

The two redeemer files were written at `0fe51d0`, where the renderer had no
deposit or refund rows (see "The views recorded for the redeemer lines"); they
are no longer that commit's output byte for byte. The proposal deposits come
from the proposals of the transaction `SignViewRedeemerSpec` builds, and the
registration and deregistration amounts from the certificates of
`Support.SignViewScripts.scriptsTransaction`.

## The pin moved to v0.7.0.0 (`LedgerPinSpec`)

`cabal.project` pins the library at the commit of its tag `v0.7.0.0`:
`280d88518c65572f41c39e795851f1cfffaa1b85`, from
`git ls-remote` of its origin, which names the same commit for `v0.7.0.0^{}`.
The `--sha256` is `1dnilifg6z6l4k33favqlnx6xzyabkb29i0dgiawi2fkwyz29s5k`, from
`nix flake prefetch` of that commit converted to base 32; the same command
gives `0fcl75bphcj36l19n5vrg125jwjfxzn4s8y1kd1cmakp96dcgsr5` for the commit of
`v0.6.6.0`, the value the file held before, so the method is the one the file
uses.

## The pin moved to v0.7.1.0 (`LedgerPinSpec`)

`cabal.project` pins the library at the commit of its tag `v0.7.1.0`:
`28d369ba45b5734553d34fd278c48a682a011733`, from
`git ls-remote` of its origin, which names the same commit for `v0.7.1.0^{}`.
The `--sha256` is `0zfhpa5wr7171wlrx54rv7pz94njsz1inwvx4ald1qvcccs4lvy4`, from
`nix flake prefetch` of that commit converted to base 32; the same command
gives `1dnilifg6z6l4k33favqlnx6xzyabkb29i0dgiawi2fkwyz29s5k` for the commit of
`v0.7.0.0`, the value the file held before, so the method is the one the file
uses.

## The pin moved to v0.7.2.0 (`LedgerPinSpec`)

`cabal.project` pins the library at the commit of its tag `v0.7.2.0`:
`586593f3aa393deccb8798f84307b950378c4a4f`, from
`git ls-remote` of its origin, which names the same commit for `v0.7.2.0^{}`
(the tag object is `3adf2fc93692d7aacb033805bb56e504aa8f18f7`).
The `--sha256` is `19cbs780g8gb33z1cyj2rghwbqpvlywlxb3fz4g1cmifcxxbaxcc`, from
`nix flake prefetch` of that commit converted to base 32; the same command
gives `0zfhpa5wr7171wlrx54rv7pz94njsz1inwvx4ald1qvcccs4lvy4` for the commit of
`v0.7.1.0`, the value the file held before, so the method is the one the file
uses.

## `vendor-bundle.json`

A copy of the epic 95 fixture `vendor-payment.bundle.json`, byte for byte: a
version 2 bundle of one mainnet transaction (six producers, two signers), a
vendor payment in which one owner gives ADA and tokens to another and a third
pays the fee. sha256
`80c5900ee34b8bbc78dfe522dfeef710523c2f077f955e277f462e4c4140ddc9`.

## `vendor-view.golden.txt`

The standard error of

    cwt sign vendor-bundle.json --signing-key-vault <a file> \
        --network-magic 764824073 --passphrase-fd 900

up to the refusal on the passphrase (status 25), with no rule set. No key is
read. The spec compares the whole of standard error with this file, read as
UTF-8, and computes the figures of the first lines from the ledger's decoding.

## `machine-rows-*.txt`

The tab-separated rows of each recorded view as they were before the view
opened with the net flow, one file per golden, taken with

    git show 4769da7:<golden> | grep -P '\t'

They are not regenerated. The spec compares them with the rows of the golden
files of today, and the treasury rows are also where the recorded spelling of
the treasury's addresses is read from.

## The views with names and the signer list

`treasury-view.golden.txt` and `vendor-view.golden.txt` changed, and
`treasury-own-view.golden.txt` and `vendor-own-view.golden.txt` were added,
for the names beside every address and key. The four were written before the
program could produce them, by applying the layout of the requirement to what
the program wrote at commit `47d9687`; the specs compare the whole of standard
error with them.

`treasury-own.ttl` and `vendor-own.ttl` are own keys files: `signer.payer` and
the enterprise address, both on the payment key hash of one listed signer of
the bundle (the third of the treasury bundle, the first of the vendor bundle).
The spec compares their entities with `Support.LocalOverlay.payerOverlay` of
the hash and address it decodes from the bundle.

`vendor-own-view.golden.txt` is the view under the package
`Support.LocalOverlay.inertPackage` writes, which the spec builds in a
temporary directory: an own keys file needs a rule set.

## `machine-rows-treasury-own-view.txt`, `machine-rows-vendor-own-view.txt`

The tab-separated rows of the two views with an own keys file, from a `cwt`
built from commit `47d9687` (the build tree differed from it only under
`specs/`). Run in the repository root, the vault any file, descriptor 900
closed:

    cwt sign test/fixtures/signer-view/treasury-bundle.json \
        --signing-key-vault <a file> --network-magic 764824073 \
        --passphrase-fd 900 \
        --rules test/fixtures/signer-view/internal-movement \
        --local-overlay test/fixtures/signer-view/treasury-own.ttl \
        2>&1 | grep -P '\t' \
        > test/fixtures/signer-view/machine-rows-treasury-own-view.txt

    cwt sign test/fixtures/signer-view/vendor-bundle.json \
        --signing-key-vault <a file> --network-magic 764824073 \
        --passphrase-fd 900 \
        --rules <the directory inertPackage wrote> \
        --local-overlay test/fixtures/signer-view/vendor-own.ttl \
        2>&1 | grep -P '\t' \
        > test/fixtures/signer-view/machine-rows-vendor-own-view.txt

They are not regenerated.
