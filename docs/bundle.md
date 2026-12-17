# Bundle v1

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
| `version` | the number `1`. Any other value is refused by name. |
| `command` | text: the name of the command that wrote the bundle. |
| `networkMagic` | number: the network the transactions are built for. |
| `stateToken` | text or `null`, and may be absent. Opaque: set by the caller, carried verbatim, never interpreted. |
| `signers` | a non-empty list of bech32 addresses that must sign. |
| `transactions` | a non-empty list, in submission order. |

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

Whether the `signers` list is complete cannot be checked offline: a
required signer is covered when some listed address carries its key
hash, and a key that a transaction needs only because it owns an input
is found by the submitting side, which sees the chain.

`cwt bundle check FILE` runs them:

| outcome | exit status | output |
|---|---|---|
| every check passes | 0 | one summary line on standard output: `ok: transactions=N signers=M networkMagic=K` |
| checks fail | non-zero | one line per failed check on standard error, nothing on standard output |
| the file cannot be read | non-zero | one line on standard error naming the file and why |
| the file is not a bundle | non-zero | one line on standard error naming the first thing wrong with it |

Each failure line starts with the name of its check and a colon: the
five names above, and `version`, `field` and `envelope-type` for a file
that is not a readable version 1 bundle. A bundle that fails several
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
order it reads the rule set, when one is configured (see [Rules](#rules)),
reads and checks the bundle (the checks above), compares the network
setting, when one is given, with the bundle's `networkMagic`, applies the
rules, refuses the development passphrase variable on a public network (a valid
`--passphrase-fd` wins over `CWT_PASSPHRASE`, so with a descriptor given the
variable is not consulted and not refused), checks that no witness file
exists yet, shows on standard error what each
transaction pays, and only then asks for the passphrase and opens the
vault. The key must be among the bundle's signers. One file per
transaction is then written exclusively, `<identity hex>.witness`, in
`--out DIR` or the directory of the bundle, and its path is printed on
standard output. A refusal leaves no file behind and ends with status 25:
the files this command wrote before a failure are removed again, and only
those. When one cannot be removed, standard error names each witness file
left on disk, and the status is still 25. One window is accepted: if another program replaces a
witness file while `sign` is rolling back, the replacement may be removed,
since the file is checked to be the one this command wrote just before it
is removed and not at the instant of removal.

The view is computed from the decoded bodies: for each transaction its
identity, its fee, each output's address, lovelace and number of assets,
and its asset flow, with the names the rule set's overlay gives. When the
asset flow cannot be shown, one line says why. The `effects` lines of the
bundle are not shown: they are the builder's claims, and nothing checks
them. The body is signed as the bundle holds it, so a transaction whose
body is encoded with indefinite-length items is signed over the hash the
ledger computes for it, not over a re-encoding.

`cwt create` makes a new key in a new vault and prints its enterprise
address, `cwt address` prints it again for a network magic; the address
is the header byte (`0x60` on a test network, `0x61` on mainnet), then the
blake2b-224 hash of the verification key, as bech32 with the prefix
`addr_test` or `addr`.

## Rules

A signer keeps their own list of what a transaction must never do, and
gives it to `cwt` as a rule set. From then on `cwt sign` signs the whole
bundle only when every transaction keeps those rules; otherwise it says
which transaction broke which rule, asks for no passphrase, reads no key
and writes no witness. `cwt bundle check` reports the same without a key.

The rule set is named by `--rules FILE`, by `CWT_RULES` (in a mounted
command tree, the mount's own prefix), or by the `rules` key of the
configuration file. Without one, no rule applies.

```mermaid
flowchart TD
    load["read the rule set"] -->|usable| checks["offline checks of the bundle"]
    checks -->|pass| evidence["evidence the rule set requires"]
    evidence -->|present| shapes["shapes on every transaction"]
    shapes -->|no violation| signer["open the signer"]
    signer -->|key in the bundle| witnesses["one witness per transaction"]
    load -->|refused| stop["refused: no key read, no witness written"]
    checks -->|refused| stop
    evidence -->|refused| stop
    shapes -->|violation| stop
```

That is the order of `cwt sign`; `cwt bundle check` stops after the
shapes. A refusal ends `sign` with status 25 and `bundle check` with
status 22.

### The rule set file

A JSON object. The paths in it are relative to the directory of the file.

```json
{
    "version": 1,
    "shapes": "shapes",
    "overlay": "operator.ttl",
    "blueprints": [
        {
            "script": "07070707070707070707070707070707070707070707070707070707",
            "file": "order.cip57.json"
        }
    ],
    "evidence": ["overlay", "typed-datums"]
}
```

| key | value |
|---|---|
| `version` | the number `1` |
| `shapes` | a directory; every `*.shacl.ttl` file in it is a rule file, and there must be at least one |
| `evidence` | a list, possibly empty, of the evidence names below |
| `overlay` | optional: a Turtle file naming what the signer watches, such as scripts by their hash |
| `blueprints` | optional: a list of `script` (56 hex digits) and `file` (a CIP-57 blueprint) that types the datums of that script |

A rule set that cannot be applied whole is refused, naming the file and
what is wrong with it: a missing or unreadable file, an unknown or
repeated key, version or evidence name, an empty shapes directory, a
construct outside the supported subset of SHACL-SPARQL, an overlay with
`owl:imports` or with an identifier that is not in the form of its type:
lowercase hex of the right length, and for a governance action
`<transaction id>:<index>`. Nothing is skipped.

### Shapes

A rule is a SHACL shape with a SPARQL constraint over the graph of the
decoded transaction, the graph of
[cardano-ledger-rdf](https://github.com/lambdasistemi/cardano-ledger-rdf).
The overlay's statements are part of that graph. This one refuses any
output under 10 ada:

```turtle
--8<-- "test/fixtures/rules/shapes/payment-minimum.shacl.ttl"
```

Each result names the transaction, the severity, the shape, the focus node
and the shape's message:

```text
transaction <id>: violation: shape <iri>, focus <node>: <message>
```

Every violation of every transaction of the bundle is reported. A result
of severity `sh:Warning` or `sh:Info` is shown on standard error and does
not refuse.

A version 1 bundle does not carry the outputs its inputs spend, so the
graph holds each input only as a reference: a rule cannot judge the value
or the address of what is spent. A transaction paying a Byron address has
no graph and is refused.

### Evidence

`evidence` says what a bundle must carry for the rules to mean anything.

| name | refuses when |
|---|---|
| `resolved-inputs` | always, for a version 1 bundle: it does not carry the outputs the inputs spend |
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
fields a datum is, so a rule cannot tell them apart.

### Limits

The check is bounded: the size of each file and of a transaction graph,
the nesting depth of a query, the number of results and the evaluation
steps. Exhausting a limit refuses and names it.

### Bundles cannot carry rules

Nothing in a bundle selects, adds or changes a rule or a requirement.
Keys such as `rules`, `shapes`, `profile`, `evidence`, `overlay` or
`blueprints` in a bundle are unknown keys and are ignored: the bundle
checks exactly as it would without them.

### Offline

Rules are applied inside `cwt`, with no network and no Java.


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

The planner of the sublibrary turns a bundle, the detached witnesses,
the outputs the inputs resolve to, where the chain holds each
transaction and the tip slot into an ordered plan, or into a refusal.

- **Checks first.** The planner runs the offline checks on the transactions
  still to send before anything else and refuses a bundle that fails
  one, with the first failed check.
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
| `Cardano.Wallet.Tools.Ledger.Rules` | the rule set and its application to a bundle |
| `Cardano.Wallet.Tools.Ledger.SignBundle` | what a signer sees of a bundle, and the witnesses it signs |
| `Cardano.Wallet.Tools.Ledger.Witness` | the ledger-typed detached witness and the assembly of a witnessed transaction |
| `Cardano.Wallet.Tools.Ledger.Submit` | the needed keys, the pairing, the plan and its refusals |
| `Cardano.Wallet.Tools.Ledger.Cli.Bundle` | the parser and runner of `cwt bundle check` |
