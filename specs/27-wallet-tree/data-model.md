# Data model (#27)

| abstraction | fields / shape | invariants |
|---|---|---|
| `WalletMount` | environment prefix; config-file source (flag/variable name and default path) | the only host-dependent input of the tree; `cwt` uses the default value exported by the library |
| `WalletCommand` | one constructor per command: `Create`, `Seal`, `Address`, `Sign` (bundle), `BundleCheck`, `SignTx`, `Submit` (slice 3), each carrying its settings record | built only by the tree's parser; no host constructs one by hand |
| per-command settings records | the values each command reads: vault path, network magic, passphrase descriptor, output directory, bundle path, witness paths, key file, work factor | each field declared once with flag, variable, config key, metavariable, description, default |
| `SubmitBackend` (slice 3) | record of functions: send one transaction; the reads the submit path needs (where each transaction sits, the tip, inputs not produced by the bundle) | narrowest set the runner calls; no Singular type |
| `Identity` | program name, release version, commit (revision, dirty revision, or unknown) | rendered `<name> <version> (commit <rev>)` |
| help corpus | list of (command line, expected stdout, stderr, exit) recorded from `cwt` | the mount example reproduces each entry after prefix replacement |

## Slice 2 rows

| abstraction | fields / shape | invariants |
|---|---|---|
| network magic setting | `Word32`, in the shared settings group | read from flag, environment and config alike; required by `create` and `address`; compared with the bundle's magic by `sign` |
| passphrase source | descriptor, development variable, or terminal | the descriptor wins; the variable is refused on magics 764824073, 1, 2 and when empty; never a flag value or config key |
| `Create` settings | vault path to create, network magic, work factor, passphrase source | exclusive create, 0600; existing path refused |
| `Address` settings | vault (signing key source), network magic, passphrase source | prints one address line |
| `Sign` settings | bundle path, output directory (flag only, default the bundle's directory), signing key source, optional network magic, passphrase source | one `<identity hex>.witness` per transaction; all paths checked free before the first write |
| signer view | per transaction: identity, outputs (address, lovelace, asset count), fee; the bundle's effect lines | computed from the decoded body; effects shown only as the builder's claims |

## Slice 3 rows

| abstraction | fields / shape | invariants |
|---|---|---|
| `ChainBackend` | `chainProvider :: Lockness.Seam.Provider`, `chainSubmitter :: Lockness.Submit.Submitter` | supplied by the host; the runner touches the chain only through it; named for the wallet so later reads extend it |
| provider settings | Koios URL, optional token file, optional network-time directory | flag, environment and config alike; token file content never printed |
| `Submit` settings | bundle path, witness paths (files or directories), optional receipt path (flag only), provider settings, network magic | every check before the first send |
| receipt | bundle-bytes hash (blake2b-256 of the exact file bytes), per transaction: identity, outcome (`confirmed`, `sent-unknown`, `not-sent`, `refused` with the ledger's answer), the effects as claims | JSON on stdout; `--receipt` writes the same bytes, exclusive create |
