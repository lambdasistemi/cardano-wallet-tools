# Bundle

A bundle is the file a transaction-building tool hands an offline
signer: the unsigned transactions of one operation in submission order,
the addresses that must sign, and what the writer claims each
transaction does. This page specifies the format, the checks that can be
made on it with no network, the witnesses that come back, and how all of
it maps one-to-one onto the CIP-0103 calls `signTxs` and `submitTxs`.

No standard file format exists for this. CIP-0103 defines a wallet API
and no file, and CIP-1854 leaves transport out of scope; a bundle is the
file form of the ordered argument that API takes.

The format, the checks and the planner are implemented by the public
sublibrary `cardano-wallet-tools:ledger`. The command `cwt bundle check`
runs the checks on a file.

## The file

One JSON object. Unknown keys are ignored; the keys below are read.

| key | value |
|---|---|
| `version` | the number `1`, or `2` for a bundle that carries `producers`. Any other value is refused by name. |
| `command` | text: the name of the command that wrote the bundle. |
| `networkMagic` | number: the network the transactions are built for. |
| `stateToken` | text or `null`, and may be absent. Opaque: set by the caller, carried verbatim, never interpreted. |
| `signers` | a non-empty list of bech32 addresses that must sign. |
| `transactions` | a non-empty list, in submission order. |
| `producers` | version 2 only, and required there: a list, possibly empty, of the transactions that produced outputs the signing transactions spend or reference (below). A version 1 file ignores the key. |

Each entry of `transactions`:

| key | value |
|---|---|
| `identity` | 64 hex digits: the hash of the transaction body, as the ledger computes a transaction id. |
| `envelope` | the transaction's text envelope: `type`, `description` and `cborHex`. |
| `deadline` | a slot number or `null`: the body's validity upper bound. |
| `effects` | a list of texts, each one line: what the writer claims the transaction does. Carried, never trusted, and not shown to a signer. |

A bundle written by the library, two transactions and one signer:

```json
--8<-- "test/fixtures/bundle/example-bundle.json"
```

The second transaction may spend an output of the first: an input that
no earlier transaction of the bundle produces has to be on the chain.

## Version 2: the transactions that produced the inputs

A version 1 bundle names what its transactions spend only by reference, so
a rule cannot judge the address or the value of an input. A version 2
bundle adds the key `producers`: the complete transactions that made the
outputs the signing transactions spend, use as collateral or reference.
They are evidence only. A producer is never signed, never submitted and
never shown as a transaction to sign.

Each entry of `producers`:

| key | value |
|---|---|
| `identity` | 64 hex digits: the hash of the producer's body bytes, exactly as they are carried. |
| `envelope` | the producer's text envelope: `type`, `description` and `cborHex`. |

Conway transactions only: a producer is a complete Conway transaction in
a text envelope of type `Tx ConwayEra`, `Witnessed Tx ConwayEra` or
`Unwitnessed Tx ConwayEra`. A producer of another era is refused as
`producer-envelope`.

`cwt send --bundle` writes version 2, carrying the transactions it reads
from the chain's transactions read, in the form the block holds them. When
it cannot read every one, or the result does not pass the checks below, it
writes version 1 and says why in one line on standard error. A candidate
that the checks refuse because an address of it is on the other kind of
network than the settings name (`transaction-network`, see
[Offline checks](#offline-checks)) is not written as version 1: the send is
refused with status 27, with the same lines, and no file is written.

### How a reference resolves

The references to resolve are the ones the decoded bodies of the signing
transactions name, in three positions, each kept apart: spending inputs,
collateral inputs and reference inputs. Nothing the bundle says about its
own inputs is read. Every reference resolves against exactly one source:

- an earlier signing transaction of the bundle, or
- exactly one carried producer.

The producer is found by the hash of the body bytes as carried, so a body
that is not canonically encoded and whose identity is the hash of those
bytes is accepted. The same body under another identity is refused as
`producer-identity`. A bundle in which the resolution fails is refused
before any signer is opened, by `cwt bundle check`, `cwt sign` and
`cwt submit` alike, whether or not a rule set is configured.

A collateral-return output is not an output a reference can resolve to:
the reference one past the last output of a producer that carries a
collateral return is refused as `collateral-return`, whatever the source.

### What reaches the rules

From a producer, only the outputs a signing transaction references enter
its graph, each with the transaction's identity: no witness, validity
flag, auxiliary data, input, fee, mint or certificate. An output nothing
references takes no part, and cannot satisfy or trigger a rule. The
evidence carries no `rdf:type` of the transaction class, so a query that
requires `?x a cardano:Transaction` finds the signing transaction alone.
A shape selects its focus nodes by `sh:targetClass`, which takes the
instances of a class and of its subclasses, or by `sh:targetSubjectsOf`,
which takes the subjects of a predicate; a shape with several targets
judges each focus node once. A shape that selects by a predicate the
evidence also carries, such as `cardano:hasOutput`, does see it.
Such a result, and any result whose focus is a node only the evidence introduces (its
transaction, its output, the datum of an output), is reported with the
text `focus is producer evidence, not a signing target` and the producing
transaction, and is refused or shown like any other; nothing is dropped.
To restrict a shape to the signing transaction, target the class with
`sh:targetClass cardano:Transaction`, a class the evidence does not use
for its own nodes, or anchor the query on it, as the self-swap shape does:
`$this a cardano:Transaction`.

An output the transaction graph cannot hold (one paid to a Byron address)
matters only when something references it. A Byron address in a position
of a producer that nothing references, an output or the collateral return,
never changes the outcome. A referenced output at a Byron address (a
spending, collateral or reference input) cannot enter the rule graph:

- with a rule set, the bundle is refused before any key is opened, by
  `cwt bundle check` and by `cwt sign`, with a line that names the
  reference and says `Byron address: cannot enter the rule graph`;
- with no rule set, the signer's view keeps the rows it can show and adds one
  line for each such input, naming the reference, the Byron address (`byron:` and its bytes in hex, as the view spells the address of an
  output) and what the output holds, from the resolution, and signing goes
  on, as it does for a version 1 bundle. The line is there also when the
  transaction itself pays a Byron address and its asset flow cannot be
  shown; with a rule set, both refusals are reported.

### What resolving offline does not prove

Resolution shows that the bundle is consistent with itself: every
reference points at an output of a transaction the bundle carries, by
the hash of its body. It makes no network call, and it does not prove:

- chain inclusion: that a producer is, or ever was, in a block;
- successful execution: that a producer's scripts passed, or that it was
  valid at all (a producer the chain marks invalid made none of its
  outputs);
- current unspent status: that an output is still unspent;
- network membership: that the producers are on the network of
  `networkMagic` and not on another network of the same kind. The addresses
  they pay are checked against `networkMagic` (see [Offline checks](#offline-checks)),
  and that tells mainnet from a test network only.

The submitting side, which sees the chain, is where those are found out.

## Envelopes

An unsigned transaction is the text envelope `cardano-cli` writes: the
complete Conway transaction (body, empty witness set, validity flag and
auxiliary data), not a bare body.

| | `type` | `description` |
|---|---|---|
| written | `Unwitnessed Tx ConwayEra` | `Ledger Cddl Format` |
| also read | `Tx ConwayEra`, the label `cardano-cli conway transaction build-raw` writes | `Ledger Cddl Format` |

A detached witness is the envelope `cardano-cli conway transaction
witness` writes: `type` `TxWitness ConwayEra`, `description` `Key
Witness ShelleyEra`, and a `cborHex` that is the CBOR array of the
32-byte verification key and the 64-byte signature. Both forms are
checked against the official tool's own files, read and written.

## Offline checks

Everything a bundle says about itself can be checked with no network and
no key:

| check | what is proved |
|---|---|
| `envelope` | each envelope's `cborHex` decodes to a complete Conway transaction. |
| `identity` | each recorded `identity` is the hash of its decoded transaction's body. |
| `deadline` | each recorded `deadline` is the body's validity upper bound. |
| `distinct-identities` | no identity is recorded for two transactions. |
| `signers` | every required signer of every body is the payment key hash of an address in `signers`. |

A version 2 bundle is checked further, and every failed check is reported:

| check | what is proved |
|---|---|
| `producer-envelope` | each producer's envelope is a text envelope of a complete Conway transaction. |
| `producer-identity` | each producer's recorded `identity` is the hash of its body's original bytes. |
| `duplicate-producer` | no producer is carried twice. |
| `conflicting-producer` | no two producers record one identity with different bytes, and no producer has the identity of a signing transaction. |
| `missing-producer` | every reference is to an earlier signing transaction or to a carried producer. |
| `forward-dependency` | no reference is to a signing transaction at the same position or a later one. |
| `output-index` | every reference names an output its transaction has. |
| `collateral-return` | no reference names the collateral-return output of a producer. |
| `extraneous-producer` | every carried producer is the source of some reference. |

The checks of the version 2 table come after the five above, in the order of the table, and for each check in the order of the bundle. A fault the codec finds (`field`, `version`, `envelope-type`) stops the reading before these checks run, so a second fault in the same file may be hidden until the first is mended.

Two more checks compare the bundle with its `networkMagic`, the one for
mainnet (764824073) or the one for a test network (any other):

| check | what is proved |
|---|---|
| `transaction-network` | every address a transaction names is of the kind of network `networkMagic` declares: each output, the collateral return, the reward account of each withdrawal, the network field of the body when it has one, and, in a version 2 bundle, the address of each resolved spending, collateral and reference input. |
| `signer-network` | every address in `signers` is of that kind. |

The two are reported separately, one line for each address that disagrees,
and each line names the address, its place in the transaction when it has
one, and the declared magic. An address carries one bit of network, so the
guard tells mainnet from a test network and cannot tell one test network
(preprod, preview, a development network) from another: a bundle declaring
magic 1 whose addresses were made for magic 42 passes.

Whether the `signers` list is complete cannot be checked offline: a
required signer is covered when some listed address carries its key
hash, and a key that a transaction needs only because it owns an input
is found by the submitting side, which sees the chain.

`cwt bundle check FILE` runs them. It accepts `--network-magic N` (also
`CWT_NETWORK_MAGIC` and the `network-magic` key of the wallet configuration):
when one is given and the bundle declares another, the command refuses with
the words `cwt sign` uses, `the network magic is N and the bundle is built for
network magic M`, and exits with status 22, once the checks above pass; a bundle that fails
them is reported for them first.

| outcome | exit status | output |
|---|---|---|
| every check passes | 0 | one summary line on standard output: `ok: transactions=N signers=M networkMagic=K` |
| checks fail | non-zero | one line per failed check on standard error, nothing on standard output |
| the file cannot be read | non-zero | one line on standard error naming the file and why |
| the file is not a bundle | non-zero | one line on standard error naming the first thing wrong with it |

Each failure line starts with the name of its check and a colon: the
five names of the first table, the nine of version 2, the two network checks, and `version`, `field` and
`envelope-type` for a file that is not a readable bundle. A bundle that fails several
checks at once gets several lines, in the order of the table above; for
example

```text
identity: the transaction's recorded identity … is not the hash of its body, …
deadline: the transaction … records deadline 4000 and its body's validity upper bound is 1000
signers: the key hash … is required by the transaction … and no signer address covers it
```

## Witnesses

A witness is detached from the transaction it signs: the signer's
verification key and its Ed25519 signature over the transaction's
identity, the blake2b-256 hash of the body bytes. Signing changes only
the witness set, so the body and the identity are the same before and
after.

A witness belongs to the body whose identity its signature verifies
over. The name of the file that holds it plays no part, and a witness
that verifies against no body of the bundle is refused.

## Signing a bundle

`cwt sign BUNDLE` signs every transaction of a bundle offline. In this
order it reads the rule set package and its pinned identity, when one is configured (see [Rules](#rules)),
and the signer's own overlay joined to it (see [Local overlay](#local-overlay)),
reads and checks the bundle (the checks above), compares the network
setting, when one is given, with the bundle's `networkMagic`, applies the
rules, and refuses the development passphrase variable on a public network (a valid
`--passphrase-fd` wins over `CWT_PASSPHRASE`, so with a descriptor given the
variable is not consulted and not refused). Then it reads the key file, or
the header of the vault together with the address a
[context layer](context.md) records for it, checks that no witness file
exists yet, shows on standard error who gains, who loses and what each
transaction pays, then the block
[before you sign](#what-is-shown-right-before-the-passphrase), and only
then asks for the passphrase and opens the
vault. The key is compared with the bundle's signers right after it is
opened, before the signer is announced and before anything is signed: a
key whose hash is not the payment key hash of any address in `signers`
is refused, naming its address on the bundle's network and its key hash,
with status 25 and no witness written. A key file is compared before the
view is shown. The line that announces the signer
ends with the entry of the signer list that the key is, as in
`cwt: signing with vault <path>, no identity, bundle signer 3`. A refusal
of a key that is no signer reads:

```
cwt: No matching signer. No witness written. The signing key addr_test1vz2xxh8kldpmj8pnkw90wx9gm3faq4z69vm4l8gw9593p8gg0unat (key hash 94635cf6fb43b91c33b38af718a8dc53d0545a2b375f9d0e2d0b109d) is not among the bundle's signers
```

The address is the one `cwt address` prints for that key on the same
network. One file per transaction is then written exclusively,
`<identity hex>.witness`, in `--out DIR` or the directory of the bundle,
and its path is printed on standard output. A refusal leaves no file behind and ends with status 25:
the files this command wrote before a failure are removed again, and only
those. When one cannot be removed, standard error names each witness file
left on disk, and the status is still 25. One window is accepted: if another program replaces a
witness file while `sign` is rolling back, the replacement may be removed,
since the file is checked to be the one this command wrote just before it
is removed and not at the instant of removal.

The view is computed from the decoded bodies, and from the witness set for
the witness scripts and the redeemers. It is written as UTF-8, whatever the
locale. Its first line names the network of the bundle:
`network: Mainnet · real ADA`, `network: Preprod`, `network: Preview` or
`network: Development network (magic N)`. The addresses tell mainnet from a
test network (see [Offline checks](#offline-checks)); Preprod, Preview and a
development network are told apart
only by the magic the bundle declares, so their name and their dates rest on
it. The line that says which rules were applied comes next, then the local
overlay line when there is one, the `names:` line and the bundle's signer
list (see [Names on the view](#names-on-the-view)).

Each transaction opens, under its identity, with `net flow by owner:`: what
each owner loses or gains, computed
from the decoded body and the outputs its spending inputs reference, and from
nothing the bundle says about itself. An owner is a payment credential, so
its addresses are added up; a Byron address is its own owner. A line gives
the net ADA, signed, with thousands separated by commas and six decimals, or
`no net change in ADA`, then the name of that credential, or the whole
address followed by `(unnamed)`, then `[bundle signer N]` when the key is in
the signer list, then `(N addresses)` when it appears under more than one.
Owners come in the order they first appear in the inputs, the withdrawals and
the outputs. Under an owner that both spends and receives ADA one line gives
both amounts, and each token it spends or receives has a line: the whole
asset id, the name in quotes when it is printable ASCII (after a valid CIP-67
label, which is not shown), and the signed quantity in raw units, or
`no net change` with both amounts. The mark
`(fee payer)` is on the one owner whose net ADA is exactly minus the fee and
whose tokens do not change, which comes last; with none, or more than one,
no line has it.

What else moves value has its own line. A withdrawal is taken from
`rewards of <name>`, or `rewards of <stake address> (unnamed)`
(a withdrawal of zero has no line);
the deposits and refunds the body states are `deposits held by the ledger`
and `deposits returned by the ledger`; each token minted or burned is a
`minted` or a `burned` line. With these the ADA of the lines adds up to minus
the fee and the donation, and each token to its mint. When it does not, the
difference is a line of its own, folded into no owner. An ADA difference
reads `deposits or refunds the transaction does not state` when a
certificate can hide one (a pool registration, or a registration or
deregistration that states no amount), and otherwise
`does not balance:`, the difference, and that the ledger would refuse it. A
token difference always reads `does not balance:`, whatever the
certificates. When a spending input is not resolved, as in every version 1
bundle, the block is one line saying that the flow
cannot be computed, and no net is shown.

After the block, `valid from:` and `valid until:` give the validity bounds of
the body. On Mainnet, Preprod and Preview a bound is a UTC date with its
slot, and the upper one is `before` that date, `exclusive`. A bound the body
does not set says `any time` or `no deadline`. On a development network the
slot is shown, and the date cannot be established offline. No clock is read,
so the view does not say whether a bound has passed.

These lines do not prove everything they show. A token name is what its
bytes spell and units are raw, and a block that names a token says that
neither the name nor a decimal scale is verified. The dates rest on the slot
length of the public network staying
one second. A script that fails
takes the collateral instead of this flow, which does not include it.

Then come the transaction's fee and treasury donation, each output's address,
ADA and number of assets, its metadata, required signers, inputs, collateral
(inputs, total, return), reference inputs, certificates, withdrawals, witness
scripts and redeemers, and its asset flow, with the names the rule set's
overlay gives. Every lovelace amount on these rows is shown in ADA. Token
quantities stay raw, as on the row of an input at a Byron address, which
lists them. The tab-separated rows of the asset flow keep raw lovelace. A
section with nothing in it says `none`,
so its absence cannot be mistaken for an omission. Output, input, collateral,
reference and return rows spell the address, the name of its payment
credential and its place in the signer list; a required signer is its key
hash, its name, and its place or `[not in the bundle's signer list]`. The
reference inputs are headed `(read, not spent)`.
An input the bundle does not resolve says `unresolved`. The metadata is
shown as the transaction's only when the hash of the auxiliary data as
carried equals the hash the body commits to; when it does not, when the
body commits to data that is not carried, or when data is carried that
the body does not commit to, one line names the hashes and none of the
data is shown. A list of text in the metadata is shown as one text, marked
with the number of items it was joined from, and every text goes through
the same filter as the rest of the view, which replaces control and
format characters other than a tab. Each redeemer shows its purpose and
the item it points at (the input, the policy or the reward account found
by the index the ledger gives it), its data as constructors, lists, maps,
integers and bytes, and its execution units; they are shown as carried
and are not checked against the script integrity hash. For a
version 2 bundle the asset flow includes the inputs: one row for each
asset an input holds, ada and each token, carrying the input's reference,
address and quantity, with trust `resolved`, whether or not a rule set is
configured. An input whose output cannot be shown (one paid to a Byron
address) is named in one line, and the rows of the others stay. When the
asset flow cannot be shown, one line says why. The `effects` lines of the
bundle are not shown: they are the builder's claims, and nothing checks
them. The body is signed as the bundle holds it, so a transaction whose
body is encoded with indefinite-length items is signed over the hash the
ledger computes for it, not over a re-encoding.

A transaction with a treasury donation (body field 22) shows one line
`donation N ADA` right after the fee line, and its asset flow has a
`donation` row right after the `fee` row, with the same columns; a
transaction without a donation shows neither. The donation is no output:
it leaves the transaction like the fee, and the view shows it beside the
fee. A withdrawal
is shown in the withdrawals section and as a `withdrawal` row of the
asset flow. A deposit the transaction pays is a `deposit` row and a
deposit it takes back is a `refund` row, with the same columns as the
fee row: the reference column names what the deposit is for (a
certificate class such as `RegDeposit` or `UnRegDeposit`, or `Proposal`)
and the quantity is the deposit the transaction carries for it, or
`<unknown>` where it does not carry it (a pool registration, and the
older registration forms with no deposit field). The deposit or refund
of a certificate is also shown in the certificates section. A bundle and a copy that differ only by a larger
donation do not have the same view.

Under each output of the transaction, and under the collateral return, the
view says what the output's datum is, one line for each part, indented
below the row. For an inline datum the line is `datum:` and its contents, as raw
plutus data in the notation the redeemers use (`Constr n [...]`, integers
in decimal, bytes as `0x` and hex). For a datum given by hash the line is
`datum hash:` and the hash, and when the witnesses carry it, the datum is
shown too, as `datum (from the witnesses):`.
When the rule set package has a blueprint for the script at the output's
address and the blueprint decodes the datum, the datum is shown by
the names the blueprint gives its fields, after the constructor index the
datum has (`datum: Constr 0 {amount: 42}`), the fields in the order the
blueprint library returns them, a list in brackets and a map as a list of
`key` and `value`. A datum the blueprint does not decode is shown raw,
followed by the line `datum does not match the blueprint of its script`.
There is no line when an output has no datum, so a view of a bundle with no
datum is unchanged. Names a blueprint gives go through the same filter as the
rest of the view, and bytes are always hex.

With a rule set package, each redeemer line names what the redeemer drives,
found in the body by the index the ledger gives it. A `spend` line carries
the name of the payment credential of the input it spends and its place in
the signer list, or nothing when it has no name, since the line shows no
address; it says `unresolved` for an input the bundle does not resolve, so
a redeemer line says `unresolved` where the row of the input does. A `mint`
line carries the name of the policy when it has one. A `reward` line spells
the reward account and its name, as the withdrawal does. A `certifying` line gives the index and
the kind of the certificate, in the words of the certificates section (`certifying 0
delegation`), and a `voting` line the voter: `committee hot key` or
`committee hot script`, `DRep key` or `DRep script`, with its hash, or
`stake pool` with the pool, each hash followed by its name; a `proposing`
line gives the index of the proposal.
An index the body holds nothing at is spelled as it always was.

When the blueprint of the script the ledger runs for the purpose decodes the
data, the redeemer is typed by the names the blueprint gives its fields, after
the constructor index and in the notation of a typed datum
(`Constr 0 {bond: {}, payee_output_index: 1, successor_index: 0}`). That
script is the payment script of the output a `spend` redeemer spends, the
policy of a `mint`, the script of the credential of the reward account, of the
certificate or of the voter, and the guardrail script of a parameter change or
of a treasury withdrawal that a `proposing` redeemer points at; an input the
bundle does not resolve has none, so its redeemer is shown as carried. Data the
blueprint does not decode is shown as carried, followed by the line
`redeemer does not match the blueprint of its script`. With no blueprint for
the script, the data is shown as carried. Names a blueprint or an overlay
gives go through the same filter as the rest of the view. The redeemer of an
advance of the checkpoint register of cardano-keri, under its rule set
package, reads:

<!-- redeemer-example -->
```text
  redeemers: 1 (shown as carried, not checked against the script integrity hash)
    spend 74fa79a05b9667bf5858571fa4b1aa94588ff71a6e4de2d42e09dc91bb67f159#0: Constr 0 {bond: {}, payee_output_index: 1, successor_index: 0} (mem 0, steps 0)
```

and the same redeemer with a field the blueprint does not declare reads:

<!-- redeemer-mismatch-example -->
```text
  redeemers: 1 (shown as carried, not checked against the script integrity hash)
    spend 74fa79a05b9667bf5858571fa4b1aa94588ff71a6e4de2d42e09dc91bb67f159#0: Constr 0 [1, Constr 0 [], 0, 99] (mem 1005, steps 2005)
    redeemer does not match the blueprint of its script
```

Without a rule set a redeemer line names nothing and types nothing; a reward
account on it reads `(unnamed)`. A transaction with no redeemers says
`redeemers: none`.

The scripts, certificates and withdrawals of a transaction are shown as
carried. The reference scripts, certificates and withdrawals come from
the body; the witness scripts come from the witness set, which the body
does not commit to, so two bundles with the same body and the same
identity can list different witness scripts. An output, or the collateral return, that carries a reference
script gets a row under it, `reference script`, with the script's hash,
its language (native, Plutus V1, V2 or V3) and its size in bytes, the
size the ledger counts for the script. The `witness scripts` section
lists each script of the witness set by hash and language, in the order
of the hashes, the hash being the one the ledger computes for the script. The `certificates` section lists each certificate of the
body in the order of the body, with its index (the one a redeemer's
`certifying` points at), its kind (registration, deregistration,
delegation, registration and delegation, DRep registration,
deregistration and update, committee hot key authorization and cold key
resignation, pool registration and retirement). A stake, DRep or
committee credential is shown as `key` or `script` and its hash; a pool,
in a registration, a retirement or a delegation, is shown by its hash
alone, with no marker. Where the certificate carries one,
the deposit or refund is shown in ADA (a registration or
deregistration that does not state it shows none), the delegation
target is a pool, a DRep key or script, or `always abstain` or `always
no confidence`, and a retirement shows its epoch. The `withdrawals`
section lists each withdrawal with its reward address and its ADA,
in the order the ledger keeps them. A section with
nothing in it is stated as `none`. A credential, a pool and a reward
address are each followed by their name, or by `(unnamed)`: the name of the
entity that declares the same bytes as the kind of that use (a stake, DRep
or committee key or script, a pool), never one that declares them as another
kind. A script carried by an output or by the witness set is a program and
not an owner: it takes the names of every entity that declares its hash as
any kind of script (payment, stake, DRep or committee script) or as a
policy, since one script often serves several purposes, and nothing when
there are none; an entity that declares the bytes as a key names no script.
A pool registration shows the pool and not its pledge, cost, owners or
reward address.

`cwt create` makes a new key in a new vault and prints its enterprise
address, `cwt address` prints it again for a network magic; the address
is the header byte (`0x60` on a test network, `0x61` on mainnet), then the
blake2b-224 hash of the verification key, as bech32 with the prefix
`addr_test` or `addr`.

### What is shown right before the passphrase

The last lines on standard error before the prompt are a block headed
`before you sign:`. It names each transaction, the network, the rules, the
vault or the key file, the signing key, and what signing does. Read it before
you type the passphrase.

With a rule set package pinned and the vault's address recorded by a context
layer, `cwt sign bundle.json --signing-key-vault payment.age` ends like this
on a terminal. The `rule set:` line is written here with placeholders for the
package.

<!-- sign-session -->
```text
before you sign:
  transaction: b673ab5f6a8271847c3f4d4a96589b2f409dfbf218c48288f5225d71280f4dd0
  transaction: f2bd8b9c9067dc580b9728e6b5fcdc90501f18da77014239f34ba00cd754f4ae
  transaction: 40a704723b20854a81dd4da4435a165a4f7bbfbe580033beb5aaed83b87119c7
  network: Development network (magic 42)
  rule set: <name> <version> <identity>, identity matched
  vault: payment.age
  signing key: expected addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck (signer.payer [mine]) [bundle signer 1], as your context layer records for this vault; only the opened vault proves it
  signing writes one witness file per transaction in . and sends nothing
Sign 3 transactions, b673ab5f…, f2bd8b9c…, 40a70472…, on a development network (magic 42) with payment.age? Enter its passphrase, or Ctrl-C to refuse: 
cwt: signing with vault payment.age, no identity, bundle signer 1
```

The prompt names each transaction by the first eight digits of its identity,
then the network and the file name of the vault. Ctrl-C there ends the
program with no witness. With `--passphrase-fd` or the development variable
the same block is written and nothing is asked.

An expected address is a record, not a proof. Only the opened vault proves
which key it holds. The opened key is compared with the record before
anything is signed.

With no package, the rules line is a warning. Stop, and name the approved
package with `--rules`.

<!-- sign-no-package -->
```text
  warning: no rules applied: no application rules were checked; to have them checked, stop and name the approved package with --rules
```

With a package whose identity is not pinned, two lines ask you to check it.
Compare the identity with the one the publisher gave you, or pin it with
`--rules-identity`.

<!-- sign-not-pinned -->
```text
  rule set: <name> <version> <identity>, identity not pinned
  compare that identity with the one its publisher gave you, or pin it with --rules-identity
```

With no record for the vault, the key is unknown until the vault is
unlocked. To have the address shown next time, record it with
[`cwt context vault VAULT ADDRESS`](context.md#the-commands) and run
`cwt context commit`.

<!-- sign-no-record -->
```text
  signing key: unknown until the vault is unlocked; it is then compared with the bundle's signers before anything is signed
```

When the layer records the vault under other identities only, the line names
them. Choose one with `--vault-identity`. That option also adds
`, identity L` to the vault line and to the prompt.

<!-- sign-other-identity -->
```text
  signing key: unknown until the vault is unlocked; it is then compared with the bundle's signers before anything is signed; your context layer records this vault under --vault-identity work
```

With `--signing-key` the block names the key file, and the address of the key
that was read. No passphrase is asked.

<!-- sign-key-file -->
```text
  key file: payment.skey
  signing key: addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck (unnamed) [bundle signer 1]
```

A recorded address of the other kind of network than the bundle's is shown as
recorded, followed by `, an address of another network with the same key`.

### The refusals about the key and the vault

Each ends with status 25 and writes no witness. Here they are in the order
`sign` can meet them.

<!-- sign-refusals -->
```text
cwt: not a vault: notes.age does not have the header of an age file sealed with a passphrase; no witness written
cwt: cannot open the vault heavy.age: its scrypt work factor is 19, above the limit of 18; no witness written
cwt: No matching signer. No witness written. The address recorded for the vault unlisted.age, addr_test1vr0mwh3cjw00wree8ezhmqsrckrdwm260v9pfckxgh99ujqkx9e00 (unnamed), is not among the bundle's signers: check your role and the bundle with whoever sent it
cwt: cannot open the vault other.age: the passphrase does not open it; no witness written
cwt: cannot open the vault damaged.age: the passphrase is right and the file is damaged; no witness written
cwt: cannot open the vault empty.age: it holds no payment signing key this program reads; no witness written
cwt: vault identity `cold` holds no payment signing key this program reads; no witness written
cwt: The vault opened to another key than expected. No witness written. Expected addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck (unnamed), as your context layer records; the vault replaced.age holds addr_test1vqmpksym3td2dmfz4wh8jrwj7xf2jlwvrq75qzrmz7lk20gg5s467 (unnamed)
```

| the refusal says | what to do |
| --- | --- |
| not a vault | check the path; a vault is an age file sealed with a passphrase, such as `cwt seal` and `cwt create` write |
| the work factor is above the limit | seal the signing key again with `cwt seal`, without a higher `--work-factor` |
| the recorded address is not among the bundle's signers | check your role and the bundle with whoever sent it; if the record is wrong, correct the address in `context.json` and the key declared in `self.ttl`, then run `cwt context commit` |
| the passphrase does not open it | type it again, and check that it is the passphrase of this vault |
| the passphrase is right and the file is damaged | restore the vault from a copy you keep |
| it holds no payment signing key | check that you named the right vault |
| the identity holds no payment signing key | choose another identity with `--vault-identity` |
| the vault opened to another key than expected | do not sign; find out why the file at this path holds another key; only if you replaced the vault yourself, correct `context.json` and `self.ttl`, then run `cwt context commit` |

A refusal of a key that is no signer of the bundle is quoted above. Sign with
a key the bundle asks for, or check the bundle with whoever sent it.

A file that is not a vault and a work factor above the limit are refused
before a passphrase is asked for, or read from the descriptor. So is a
recorded address that is no signer, when its record is matched before the
prompt. When the key is unknown until the vault is unlocked, the record of
the opened identity is compared after the passphrase.

A damaged passphrase stanza cannot be told from a wrong passphrase, and
reads like one.

### Names on the view

Every row a person reads spells an owner one way: the address or hash, then
its name in parentheses, or `(unnamed)`. A row of the net flow and a `spend`
redeemer give a name alone when there is one. Names come from files and
from nowhere else: the overlay of the rule set package, and the signer's own
files, which are the overlay of `--local-overlay` and the `self.ttl` of the
[context layer](context.md). Nothing in the bundle, its metadata, its `effects`
or the command line names anything. The head of the view says so:

```text
names: from the rule set package, or from your local overlay when marked [mine]; unnamed: neither names it
```

With a context layer in use it says:

```text
names: from the rule set package, or from your context layer or local overlay when marked [mine]; unnamed: neither names it
```

With no rule set package it says instead:

```text
names: none, no rule set package is applied; every address and key is unnamed
```

The package's names come first, then the signer's own, each marked `[mine]`,
each group in alphabetical order. The mark depends on which file gives the
name, not on the text of the label: a `[` or `]` in a label is shown as `(` or
`)`, control and format characters, the tab too, are replaced, and a label
with nothing visible is no name. A label that is the address of the key it
names, as the one `cwt local-overlay` writes for the rules, is no name either.
When the signer's own overlay has only such a label for a key, the key reads
`[mine]`, and `X, [mine]` when the package names it `X`. When only the package
has such a label, the key reads `(unnamed)`.

The signer list comes under the `names:` line, numbered from 1 in the order of
the bundle, each entry with its name:

```text
bundle signers listed: 2
  1: addr_test1vz2xxh8kldpmj8pnkw90wx9gm3faq4z69vm4l8gw9593p8gg0unat (unnamed)
  2: addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck (signer.payer [mine])
```

An address or key hash on a later row that is one of these keys says
`[bundle signer N]`, with every place it has.

What the names and marks do not prove:

- A name is the claim of the file it comes from. `cwt` does not check that the
  key belongs to whoever the label says.
- A name covers the payment credential of an address and not its stake part:
  two addresses with one payment key and different stake parts have the same
  name.
- The signer list is the bundle's own claim of who signs. It is not evidence
  that a listed key is anyone's in particular.
- Letters that look alike, from different alphabets, are not detected.

## Rules

A signer keeps their own list of what a transaction must never do, and
gives it to `cwt` as a rule set package. From then on `cwt sign` signs the
whole bundle only when every transaction keeps those rules; otherwise it
says which transaction broke which rule, asks for no passphrase, reads no
key and writes no witness. `cwt bundle check` reports the same without a
key.

The package is a directory, named by `--rules DIR`, by `CWT_RULES` (in a
mounted command tree, the mount's own prefix), or by the `rules` key of the
configuration file. Without one, no rule applies. A committed
[context layer](context.md) may pin the packages that are accepted, and
one pin applies without being named. `cwt` reads it only
through the loader of
[cardano-ledger-rdf](https://github.com/lambdasistemi/cardano-ledger-rdf);
the format, its refusals and its identity are specified in
[the rule set package](https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/).

```mermaid
flowchart TD
    load["read the rule set package"] -->|usable, identity as pinned| checks["offline checks of the bundle"]
    checks -->|pass| evidence["evidence the package requires"]
    evidence -->|present| shapes["rules on every transaction"]
    shapes -->|no violation| signer["open the signer"]
    signer -->|key in the bundle| witnesses["one witness per transaction"]
    load -->|refused or another identity| stop["refused: no key read, no witness written"]
    checks -->|refused| stop
    evidence -->|refused| stop
    shapes -->|violation| stop
```

That is the order of `cwt sign`; `cwt bundle check` stops after the
rules. A refusal ends `sign` with status 25 and `bundle check` with
status 22, a refused package and an identity mismatch included.

### The identity

A package has an identity: `sha256:` and 64 lowercase hex digits, a digest
of every file of the directory. A publisher announces it with the
package. The signer pins it with `--rules-identity IDENTITY`, with
`CWT_RULES_IDENTITY` (in a mounted command tree, the mount's own prefix), or
with the `rules-identity` key of the configuration file, and `cwt` then
uses the package only when the directory has exactly that identity. A pin
with no package named is refused as a usage error, before anything is
read.

Whether or not an identity is pinned, `cwt` says which rules it applied. With
a package, the line names it and says whether its identity was checked
against a pin. `bundle check` prints:

```text
rule set: <name> <version> <identity>, identity matched, vocabulary <iri> <vocabulary version>
rule set: <name> <version> <identity>, identity not pinned, vocabulary <iri> <vocabulary version>
```

`<identity>` is `sha256:` and 64 lowercase hex digits. The first line is for a
package whose identity was pinned, with the flag, the variable or the key of
the configuration file: it has the identity pinned, since a package with
another identity is refused, as below. The second is for a package that
nothing pinned. `bundle check` prints the line on standard error, whatever
the bundle's outcome, once the package is read. `sign` prints it, without the
vocabulary, right after the network line among the lines it shows before it
asks for the passphrase. When the rules refuse the bundle it prints it before
the violation lines:

```text
rule set: <name> <version> <identity>, identity matched
rule set: <name> <version> <identity>, identity not pinned
```

With no rule set package, the one line of both commands, on standard error
(`bundle check` prints it where it would print the `rule set:` line, `sign`
right after the network line), is:

```text
no rules applied
```

The summary of `bundle check` on standard output is the same in every case.

After that line, and before the `local overlay:` line, both commands print
which [context layer](context.md) is in use, or `context: none in use`.

A package that is refused, or that has another identity than the pin,
gives one line on standard error, with the directory and the loader's
reason, and nothing is read after it: not the bundle, not the key, not the
passphrase. For a pin that does not match:

```text
rule set refused: <dir>: package root: identity mismatch: pinned <identity>, found <identity>
```

Changing any byte of the directory, a file the manifest does not name
included, changes its identity.

### The package

A directory with a `rule-set.json` at its root. It is the format of
cardano-ledger-rdf, linked above; this is a package with one rule, an
overlay and a blueprint:

```json
{
    "format": 1,
    "name": "operator-rules",
    "version": "1.0.0",
    "vocabulary": {
        "iri": "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano/transactions",
        "version": "0.1.0-phaseA"
    },
    "evidence": ["typed-datums"],
    "overlay": "overlay/operator.ttl",
    "blueprints": [
        {
            "script": "07070707070707070707070707070707070707070707070707070707",
            "file": "blueprints/order.cip57.json"
        }
    ],
    "rules": [
        {
            "file": "rules/payment-minimum.shacl.ttl",
            "examples": {
                "violating": [
                    { "transaction": "examples/payment-minimum/violating.hex" }
                ],
                "satisfying": [
                    { "transaction": "examples/payment-minimum/satisfying.hex" }
                ]
            }
        }
    ]
}
```

| key | value |
|---|---|
| `format` | the number `1` |
| `name`, `version` | what the package calls itself; `cwt` prints both |
| `vocabulary` | the ontology the rules are written against and its version |
| `evidence` | a list, possibly empty, of the evidence names below |
| `overlay` | optional: a Turtle file naming what the signer watches, such as scripts by their hash |
| `blueprints` | optional: a list of `script` (56 hex digits) and `file` (a CIP-57 blueprint) that types the datums of that script |
| `rules` | at least one rule file, each with transactions it must flag and transactions it must not |

A package that cannot be applied whole is refused, naming the file and the
reason: a missing, unreadable or linked file, a path leaving the package,
an unknown or repeated key, an unsupported format or vocabulary, a
construct outside the supported subset of SHACL-SPARQL, an overlay with
`owl:imports` or with an identifier that is not in the form of its type.
Nothing is skipped. The directory of an older rule set file (a `rules.json`
that names a shapes directory) is not a package and is refused the same
way.

`cwt` does not run the examples. They are the publisher's evidence that
each rule fires where it must and stays silent where it must not; a
publisher checks them with the library before publishing, and the identity
pins them with the rest of the directory.

### Shapes

A rule is a SHACL shape with a SPARQL constraint over the graph of the
decoded transaction, the graph of
[cardano-ledger-rdf](https://github.com/lambdasistemi/cardano-ledger-rdf).
The overlay's statements are part of that graph. This one refuses any
output under 10 ada:

```turtle
--8<-- "test/fixtures/rules/packages/payment-minimum/rules/payment-minimum.shacl.ttl"
```

Each result names the transaction, the severity, the shape, the focus node
and the shape's message:

```text
transaction <id>: violation: shape <iri>, focus <node>: <message>
```

Every violation of every transaction of the bundle is reported. A result
of severity `sh:Warning` or `sh:Info` is shown on standard error and does
not refuse.

A rule may use `SELECT` or `SELECT DISTINCT` over triple patterns,
`FILTER` comparing integer expressions made of `+`, `-`, `*` and
brackets and joined by `||`, `FILTER NOT EXISTS`, subqueries, and totals
with `SUM` and `GROUP BY`. A subquery projects `$this`, which is the only variable bound
when it runs, and is joined on the variables it projects. That makes a
rule that checks value conservation possible: it sums the lovelace of the
outputs and of the resolved inputs by payment credential, each in its own
subquery, and compares the totals with arithmetic. This one reports a
credential that gets back less than it spent, minus the fee:

```turtle
--8<-- "test/fixtures/rules/packages/value-conservation/rules/value-conservation.shacl.ttl"
```

A shape that targets a class and a rule that joins comparisons with `||`
are read the same way. This one, from the signer rules of cardano-keri,
reports an output placed at a credential that the overlay names neither
as the payer nor as the application script:

```turtle
--8<-- "test/fixtures/rules/packages/target-class-and-or/rules/nothing-but-payments.shacl.ttl"
```

The other aggregates (`COUNT`, `AVG`, `MIN`, `MAX`), division, `HAVING`,
`OPTIONAL`, `UNION`, property paths and function calls are outside the
subset, and a package that uses one is refused whole.

A version 1 bundle does not carry the outputs its inputs spend, so the
graph holds each input only as a reference: a rule cannot judge the value
or the address of what is spent. A version 2 bundle gives the graph the
output of every reference and the transaction that made it, so a rule can
join an input to the address it came from. A transaction paying a Byron address has
no graph and is refused.

### Evidence

`evidence` says what a bundle must carry for the rules to mean anything.

| name | refuses when |
|---|---|
| `resolved-inputs` | the bundle is version 1: it does not carry the outputs the inputs spend. A version 2 bundle that resolves satisfies it. |
| `overlay` | the rule set names no overlay file |
| `typed-datums` | an output at a script named by a blueprint or by the overlay has a datum that the rules would not see typed (below) |

With `typed-datums`, a datum at such a script is accepted only when the
rules see it as its blueprint types it. It is refused when no blueprint of
the script decodes it, when the output names a datum hash whose datum the
transaction does not carry, when another output names the same datum hash
first and is not locked by the same script, when the decoded value is not a
constructor, and when it holds a list other than a non-empty list of keys
and values: the graph shows rules neither. The graph also does not record
which constructor a nested value is, or which of two constructors without
fields a datum is, so a rule cannot tell them apart. In a version 2 bundle the outputs the references resolve to are judged the same way, from their inline datum alone: a datum only a producer's witness set carries is not part of what its body commits to, and is not used.

### Limits

The check is bounded: the size of each file and of a transaction graph,
the nesting depth of a query, the number of results and the evaluation
steps. Exhausting a limit refuses and names it.

### Bundles cannot carry rules

Nothing in a bundle selects, adds or changes a rule or a requirement.
Keys such as `rules`, `rules-identity`, `shapes`, `profile`, `evidence`, `overlay` or
`blueprints` in a bundle are unknown keys and are ignored: the bundle
checks exactly as it would without them.

### Offline

Rules are applied inside `cwt`, with no network and no Java.


## Local overlay

A package is the same for every user, so it cannot name what is the
signer's own, such as the address that pays. The signer's own overlay is a
Turtle file of the signer, named by `--local-overlay` (its value is the
file), by `CWT_LOCAL_OVERLAY` (in a mounted command tree, the mount's own prefix) or
by the `local-overlay` key of the configuration file. `sign` and
`bundle check` join its statements to the overlay of the package before the
rules run, so a rule that matches the label `signer.payer` finds the payer.
With no context layer, the option with no rule set package named is refused as
a usage error, before anything is read, by both. With a layer, a pin of the
layer may give the package. When none does, the refusal is made once the layer
is read, still before the bundle, and ends `sign` with status 25 and
`bundle check` with status 22.

The [context layer](context.md) supersedes this file: its `self.ttl` is
joined in the same way. When `self.ttl` declares a payment key, a
`--local-overlay` file may declare no payment key that `self.ttl` does not.
When it declares none, the file may declare one, and as without a layer that
must be the key that signs.

`cwt local-overlay` writes the overlay of a key, for `sign --local-overlay`:
the payer, labelled `signer.payer`, and the same `PaymentKey` identifier
labelled with its address on the network. It takes the key as `cwt address`
does, in a vault or a file, and `--network-magic`. For the development key
of the tests on network 42:

```turtle
@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@prefix : <urn:signer:overlay#> .

:signer_payer a cardano:Entity ;
  rdfs:label "signer.payer" ;
  cardano:hasIdentifier _:signer_payer .

_:signer_payer a cardano:Identifier ;
  cardano:leafType "PaymentKey" ;
  cardano:bytesHex "94635cf6fb43b91c33b38af718a8dc53d0545a2b375f9d0e2d0b109d" .

:signer_payer_address a cardano:Entity ;
  rdfs:label "addr_test1vz2xxh8kldpmj8pnkw90wx9gm3faq4z69vm4l8gw9593p8gg0unat" ;
  cardano:hasIdentifier _:signer_payer_address .

_:signer_payer_address a cardano:Identifier ;
  cardano:leafType "PaymentKey" ;
  cardano:bytesHex "94635cf6fb43b91c33b38af718a8dc53d0545a2b375f9d0e2d0b109d" .
```

The package is loaded and its identity checked first, as without the
overlay, and the overlay does not change the identity: the pin, the
`rule set:` line and the identity of the package are the package's own.
Beside them the view names the file:

```text
local overlay: <path> sha256:<64 hex digits>
```

The line comes after the `rule set:` line and before the transactions,
before the passphrase is asked for. On the rows a person reads, a name the
overlay gives is marked `[mine]` (see [Names on the view](#names-on-the-view)).
The tab-separated rows of the asset flow keep the suffix ` [local]`, as
`` `[local]` ``. The rules see the names as written.

`bundle check` prints the same line on standard error, after the `rule set:`
line, whatever the outcome of the bundle. It opens no key. For each payment
key the overlay declares it prints one line, naming the hex and the labels of
the entities that declare it:

```text
local overlay: the payment key <hex> (<labels>) is checked when signing
```

The payment keys the overlay declares are shown and are checked when signing:
`bundle check` does not refuse on them, and `sign` refuses a key that is not
the signer's, as below.

The overlay adds only. A statement about a term the package defines, a
subject of its overlay, a shape of its rules or a term of the vocabularies
the rules are written in, is refused before the bundle is read, naming the
statement and the file:

```text
local overlay refused: <file>: the statement <subject> <predicate> <object> redefines a term the rule set package defines
```

Every payment key the overlay declares must be the key hash of the key that
signs, whatever the form of the node that declares it. The key is opened
after the view is shown; an overlay that declares another key is refused
then, before any witness is written:

```text
local overlay refused: <file>: the payment key <hex> (<labels>) is not the key hash of a key this command signs with
```

Nothing is signed after either refusal. Both end with the status of `sign`
refusing, 25.

`bundle check` refuses an overlay that redefines a term of the package before
the bundle is read, with the same refusal as `sign` in the first of the two
forms above, and ends with the status of `bundle check` refusing, 22. Its
failures are printed without the program name that `sign` puts before its own
refusals.

An identifier of the overlay that is not well formed, such as a payment key
whose bytes are not 56 lowercase hex digits, is refused by both commands, before
the bundle is read and after the statements about the package are looked at,
in a form of its own:

```text
local overlay refused: <file>: the <leaf type> bytes "<hex>" are not the lowercase hex of that identifier
```

For `bundle check` the status is 22, as for a redefinition.

## The common profile

The profile for writers and readers of bundles is below. `cwt` follows it
today: it writes the forms it names and reads the others. Where Singular
does not yet read a form, the list after it says what has to change.

- writers always emit `stateToken`, `null` when unused; `cwt` also reads
  it absent;
- both labels of an unsigned transaction are read
  (`Unwitnessed Tx ConwayEra` and `Tx ConwayEra`); `cwt` writes the first;
- a witness file holds the raw pair `[vkey, signature]` in a
  `TxWitness ConwayEra` envelope, which is what `cwt` writes; `cwt` also
  reads the pair wrapped as `[0, [vkey, signature]]`, and no writer emits
  it;
- a vault holds the key's `cardano-cli` envelope, whatever its description
  (`Payment Signing Key`, which `cwt` writes, or Singular's `Signing key
  for a singular wallet vault`): `cwt` opens both, and Singular's reader
  takes the key from `cborHex` and does not look at the description.

The cross-reader cases are tests of this repository: a bundle without
`stateToken`, an indefinite-length body signed through the ledger path, a
chained second transaction, a wrapped witness accepted on input and a
flipped signature refused.

### Changes needed on Singular's side

Listed here, not made here:

- the bundle reader refuses a missing `stateToken` ('the bundle's stateToken
  field is missing'); it reads `null` and should read an absent key as the
  same thing;
- the witness reader refuses the wrapped pair `[0, [vkey, signature]]`; it
  should accept it on input;
- the refusal of a wrong envelope type names only `Unwitnessed Tx
  ConwayEra`, though both labels are accepted: it should name both;
- an opaque text `stateToken` passes the offline checks and is refused at
  submit (`bundle-state-token-unreadable`): whether it should be refused
  earlier is the format decision, not made here.

## Submitting

`cwt submit BUNDLE` without `--witnesses` reads, for each transaction of the
bundle, the file `<identity hex>.witness` in the directory of the bundle: the
name `cwt sign` writes there. A transaction whose file is not there is not
refused for that alone; a witness that is still missing is refused with the
key hash and the directory and file name that were looked for. No other file
of the directory is read, so a witness of another bundle kept beside it is
never used. Standard error names each witness file used, in the order of the
transactions. With `--witnesses`, exactly the paths given are read, and
nothing is added to them. Signing and submitting the same bundle therefore
needs no option:

```sh
cwt sign bundle.json --signing-key-vault alice.age
cwt submit bundle.json --koios-url https://preprod.koios.rest/api/v1 --network-magic 1
```

The planner of the sublibrary turns a bundle, the detached witnesses,
the outputs the inputs resolve to, where the chain holds each
transaction and the tip slot into an ordered plan, or into a refusal.

- **Checks first.** The planner runs the offline checks on the transactions
  still to send before anything else and refuses a bundle that fails
  one, with the first failed check. For a version 2
  bundle the references of the whole bundle are resolved as it was checked,
  so that a transaction that is already on the chain still serves as the
  source of a reference of one still to send; the producers are not sent.
- **Needed keys.** For each transaction: its required signers and the
  payment key hashes of the outputs its inputs and collateral inputs
  spend. A script credential adds nothing. An input that no earlier
  transaction of the bundle produces and the caller did not resolve is
  refused.
- **Pairing.** Each witness is paired with its body by signature: it
  belongs to the transaction whose body hash its signature verifies over,
  which the checks have proved is the identity the bundle records (the
  pairing function used alone computes that hash from the decoded body).
  A witness for a key no transaction needs, a second witness for a key
  already covered, and a transaction missing a witness for a key it
  needs are refused.
- **The plan.** One step per transaction, in the bundle's order: send it
  with exactly its verified witnesses, or skip it because the chain
  already holds it. A transaction is held when the chain view gives it an
  inclusion point; any other one, whether the view says it is not on the
  chain or says nothing, is still to send and is judged the same way. A
  transaction the chain holds is not judged: it is not decoded, it needs
  no witness, its spent inputs are no longer there to resolve and its
  deadline does not matter.
- **Before the first send.** Every refusal, including a body whose
  validity upper bound is at or before the tip, is raised before the plan
  exists. There is no plan whose first steps could already have been
  sent.

## CIP-0103

CIP-0103 adds two bulk calls to the wallet API: `signTxs`, which takes
an array of transactions to sign and returns an array of witness sets,
and `submitTxs`, which takes an array of signed transactions and returns
their ids. A bundle maps onto them one to one:

| bundle v1 | CIP-0103 |
|---|---|
| `transactions[i].envelope`, the complete unsigned transaction | `txs[i].cbor`, an element of the `signTxs` argument |
| the order of `transactions` | the order of `txs`: the wallet processes the array in the order given |
| the witnesses the signer returns for transaction `i`, taken together | element `i` of the `signTxs` result: one `transaction_witness_set` per index, in the order of the input |
| a signer that cannot sign any one transaction returns no witnesses for the bundle | `signTxs` is all-or-nothing: on a sign error for any transaction, no witnesses are returned, and the error should refer to the transaction that failed |
| the signed transactions, in the bundle's order | the argument of `submitTxs`, submitted in the order given |
| `transactions[i].identity` | element `i` of the `submitTxs` result: the id of the transaction at that index |

Two differences are deliberate.

- **Failure while sending.** `submitTxs` attempts every transaction even
  after an error and reports a result per index. The plan refuses
  everything it can refuse before sending the first transaction, and
  skips the transactions the chain already holds, so that a bundle that
  was partly submitted can be submitted again without sending anything
  twice.
  `cwt submit` is this plan run against a chain backend: it sends in the
  bundle's order, waits for each transaction to be seen before the next, and
  stops on an answer that does not say whether a transaction was accepted;
  its receipt and statuses are on the [wallet commands](wallet.md) page.
- **Who holds which key.** A `signTxs` request is answered by one wallet.
  A bundle lists every address that must sign, and the witnesses may come
  from several holders, each signing the whole ordered list; the planner
  checks that together they cover every key the transactions need.

## Library

| module | content |
|---|---|
| `Cardano.Wallet.Tools.Ledger.Envelope` | the text envelopes of transactions and witnesses |
| `Cardano.Wallet.Tools.Ledger.Bundle` | the types, the codec, the offline checks and their refusals |
| `Cardano.Wallet.Tools.Ledger.Address` | the enterprise address of a verification key |
| `Cardano.Wallet.Tools.Ledger.Rules` | the rule set package a bundle is judged by, and its application |
| `Cardano.Wallet.Tools.Ledger.SignBundle` | what a signer sees of a bundle, and the witnesses it signs |
| `Cardano.Wallet.Tools.Ledger.Witness` | the ledger-typed detached witness and the assembly of a witnessed transaction |
| `Cardano.Wallet.Tools.Ledger.Submit` | the needed keys, the pairing, the plan and its refusals |
| `Cardano.Wallet.Tools.Ledger.Cli.Bundle` | the parser and runner of `cwt bundle check` |
