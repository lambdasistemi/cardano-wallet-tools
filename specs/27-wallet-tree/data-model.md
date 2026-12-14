# Data model (#27)

| abstraction | fields / shape | invariants |
|---|---|---|
| `WalletMount` | environment prefix; config-file source (flag/variable name and default path) | the only host-dependent input of the tree; `cwt` uses the default value exported by the library |
| `WalletCommand` | one constructor per command: `Create`, `Seal`, `Address`, `Sign` (bundle), `BundleCheck`, `SignTx`, `Submit` (slice 3), each carrying its settings record | built only by the tree's parser; no host constructs one by hand |
| per-command settings records | the values each command reads: vault path, network magic, passphrase descriptor, output directory, bundle path, witness paths, key file, work factor | each field declared once with flag, variable, config key, metavariable, description, default |
| `SubmitBackend` (slice 3) | record of functions: send one transaction; the reads the submit path needs (where each transaction sits, the tip, inputs not produced by the bundle) | narrowest set the runner calls; no Singular type |
| `Identity` | program name, release version, commit (revision, dirty revision, or unknown) | rendered `<name> <version> (commit <rev>)` |
| help corpus | list of (command line, expected stdout, stderr, exit) recorded from `cwt` | the mount example reproduces each entry after prefix replacement |
