# Spec — 88 the signer's committed layer, whose package pins make the rules mandatory

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/88.
Parent: #95. Class: changes behaviour (what `cwt sign` and `cwt bundle check`
refuse, a new command group, a new file format).

## Story

A co-signer runs `cwt context init`,
`cwt context pin rules-internal-movement --identity sha256:5f568da4…` and
`cwt context commit`, then `cwt sign bundle.json`. The package is applied
without being named, the view has the line
`context: <dir> sha256:… committed`, and after any edit of the layer `sign`
refuses before the passphrase, naming the changed files.

## The layer, format 1

A directory, by default `$XDG_CONFIG_HOME/cwt/context`; otherwise
`--context DIR`, `CWT_CONTEXT`, or the key `context`, in that order.

`context.json`, required:

```json
{
  "format": 1,
  "packages": [
    {"name": "…", "identity": "sha256:…", "directory": "/absolute/path"}
  ],
  "vaults": [
    {"vault": "/absolute/path.age", "vaultIdentity": "label", "address": "addr1…"}
  ]
}
```

- **layer-format** — `format`, `packages` and `vaults` are required; any
  other `format` is refused, naming it. An unknown key, at any level, is
  refused by name, and so is a key given twice. `chainBackend` and
  `locknessAnchors` at the top level are reserved: any value, not read.
  Package names are unique, and so are pairs of vault and `vaultIdentity`
  (optional). Paths are absolute. An address pays to a key: not a script, not
  a stake address, not a Byron address.
- **own-keys-file** — `self.ttl`, required, is read as a `--local-overlay`
  file is, with the same refusals. It may declare no key.
- **reserved-paths** — `names.ttl` and `rules` are refused by name, with
  words that say this version does not read them and a newer `cwt` may. Any other file or directory is accepted, covered
  by the identity where it is a file, not used, and named by `status` and
  `commit`.
- **one-read** — the layer is read once, by the package tree reader of
  cardano-ledger-rdf, and its identity is that library's `identityOfListing`
  over the same bytes that are then parsed. Links, special files and
  unprintable names are refused by that reader. No second digest of a layer is
  written.

## Outside the layer

- **committed-identity** — `context-identity` in the wallet configuration
  file, `sha256:` and 64 lowercase hex digits. It has no flag and no variable.
  It is the authority.
- **committed-baseline** — `context-baseline/<64 hex>` in the directory of the
  configuration file: the listing the identity is the digest of. One whose
  bytes are not the listing of the identity in its name is a refusal, even when
  the layer is unchanged. One that is missing is a refusal only when the layer
  changed: the files cannot then be named, and the refusal says so.

## Commands

None opens a vault, asks for a passphrase, or reads a key.

- **context-init** — creates the layer with an empty format 1 `context.json`
  and a `self.ttl` that declares no key, and says that `sign` refuses until
  `cwt context commit`. Anything already at the path is a refusal, and is not
  touched.
- **context-pin** — `pin DIR [--identity ID]` loads the package with the rule
  set loader. Without `--identity` it prints name, version, identity and the
  command that confirms, and records nothing. With another identity than the
  package's it is refused, naming both. With the right one it records name,
  identity and absolute directory; a name already pinned is replaced, and the
  old and new identity are printed.
- **context-vault** — `vault VAULT ADDRESS [--vault-identity LABEL]` records
  the expected address and declares its payment key in `self.ttl`. For the
  first key and an enterprise address the file is byte for byte what
  `cwt local-overlay` prints for that key and network. What `self.ttl` already
  holds is kept. The same record again changes nothing; another address for a
  recorded vault and label is refused, naming both.
- **context-status** — prints the directory; never committed, committed or
  changed, with the added, changed and removed files; each pin, and whether its
  package is there with that identity; each vault record; reserved fields
  present, by name only, and files not used. Status 0 whenever the layer could be read,
  changed or not. With no layer it says so and names `cwt context init`.
- **context-commit** — refuses a layer that `sign` would refuse to read.
  Prints the changes and the identity, writes the baseline, then
  `context-identity`. Unchanged since the last commit: says so, writes nothing.
  Absolute paths tie an identity to one machine: `status` and every refusal of
  a package that is not there name its path.
- **configuration-kept** — every other byte of the configuration file is kept,
  comments included; the file is created when missing; a configuration file
  that is a link is updated at its target. A file that cannot be written, or
  in which the line cannot be set safely, is a refusal that prints the line to
  add. A configuration file inside the layer is a refusal.
- **atomic-writes** — every file is written beside its target and renamed.
  `commit` interrupted at any point leaves the old commit in force or the new
  one, never a refusal caused by the interruption. The old baseline is removed
  only after the new identity is in place. Tested at the point between the
  baseline and the rename of the configuration file: the old commit still
  verifies. `context vault` writes two files: both, and what putting the first
  back needs, are written before the first rename. When the second rename fails
  the first file is put back; when it cannot be, the refusal names the file that
  changed.
- A refusal of a `cwt context` command ends with status 29, one line on
  standard error, nothing changed but in that last case.

## `sign` and `bundle check`

Refusals here come before the bundle is read, and so before any key or
passphrase, but the one on the opened key (own-keys-joined); `sign` ends with
25, `bundle check` with 22.

- **no-layer** — nothing at the default path and no committed identity:
  everything as on the base, plus the line `context: none in use`. A layer
  named by flag, variable or key that is not there is a refusal. So is a
  committed identity whose layer is not there: the refusal names the directory
  and the identity, and says to restore the one or remove the other.
- **committed-only** — a layer never committed is refused, naming
  `cwt context commit`; one that changed since is refused, naming each added,
  changed and removed file.
- **context-line** — after the `rule set:` or `no rules applied` line and
  before `local overlay:`, both commands print
  `context: <dir> <identity> committed`.
- **pin-selection** —

| committed pins | no `--rules` | pinned name | directory with a pinned identity | unpinned package | pinned package, changed or missing |
|---|---|---|---|---|---|
| none | `no rules applied` | read as a directory | read as a directory | applied, `identity not pinned` | — |
| one | applied | applied | applied | refused | refused by name |
| several | refused, lists the pins | applied | applied | refused | refused by name when it is the one chosen |

  "`--rules`" is the setting from any source: flag, variable or key. A pinned
  name wins over a directory of the same spelling; `./name` is the directory.
  With the package applied through a pin the `rule set:` line says
  `identity matched`. A directory that is not the recorded one is read from
  where it was named.
- **identity-setting-kept** — `--rules-identity` still pins what `--rules`
  names, and must hold beside the layer's pin. It never makes an unpinned
  package acceptable to a layer that has pins.
- **own-keys-joined** — the statements of `self.ttl` reach the package's rules
  and the view as those of a `--local-overlay` file do, and with no package
  they are not used. After the vault is opened the key must be one that
  `self.ttl` declares, when it declares any; the refusal names the key, and
  nothing is signed. A package rule about the signer's own key therefore
  accepts any committed own key, not only the one that signs; the page says so.
  On the view a name `self.ttl` gives is marked `[mine]`, and with a layer in
  use the `names:` line names the context layer beside the local overlay.
- **local-overlay-kept** — `--local-overlay` works as on the base, with or
  without a layer, and also when the package comes from a pin. When `self.ttl`
  declares a payment key, a `--local-overlay` file that declares one that
  `self.ttl` does not is refused before the passphrase, naming the key. A key
  both declare has the labels of both, each shown once. Help and docs say the
  layer supersedes it.
- **key-check-kept** — the opened key is still compared with the bundle's
  signers. Showing or comparing the recorded address is #83.
- `sign-tx` and `send` do not read the layer; help or docs say so.

## Documents

- **layer-page** — `docs/context.md`, in the navigation: the story, the
  complete format, the identity, the refusals, the baseline as cwt's own state and
  no part of the format, moving a layer or a package to another place or
  machine (pin and commit again),
  what is not covered (`sign-tx`, `send`, a signer who edits and commits).
- **page-is-checked** — a test reads the `context.json` example of the page
  with the program's reader, and compares the session shown with the program's
  output. `docs/wallet.md` and the help snapshots are regenerated.

## Not taken

Names for others (#89). Personal rules (#90). Showing the expected address
and comparing it with the opened key (#83). Removing a pin or a record by
command: the files are text, edited by hand and committed. Encrypting the
layer. The bundle, package and witness formats.
