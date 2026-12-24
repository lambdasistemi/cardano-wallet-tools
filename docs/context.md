# The context layer

A co-signer decides once which rule set packages are acceptable and which
keys are their own, commits that decision, and from then on `cwt sign` and
`cwt bundle check` hold every bundle to it. After any edit of the decision
they refuse, naming the changed files, until it is committed again.

The decision is a directory of text files, the context layer. Its default
place is `$XDG_CONFIG_HOME/cwt/context`. Another directory is named by
`--context DIR`, by `CWT_CONTEXT` (in a mounted command tree, the mount's
own prefix) or by the `context` key of the configuration file, in that
order.

## Set it up

```console
$ cwt context init
context layer created: /home/me/.config/cwt/context
sign and bundle check refuse it until you run cwt context commit
$ cwt context pin /home/me/rules-internal-movement
name: amaru-treasury-internal-movement
version: 0.1.0
identity: sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae
nothing recorded; to pin this package run
  cwt context pin /home/me/rules-internal-movement --identity sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae
$ cwt context pin /home/me/rules-internal-movement --identity sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae
pinned amaru-treasury-internal-movement sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae from /home/me/rules-internal-movement
to use it run cwt context commit
$ cwt context vault /home/me/signer.age addr1vx9aqvsf6gne2640jec828s25gzhk5wp2day8u24kf8mrsggdfy86
recorded /home/me/signer.age addr1vx9aqvsf6gne2640jec828s25gzhk5wp2day8u24kf8mrsggdfy86
to use it run cwt context commit
$ cwt context commit
added: context.json
added: self.ttl
committed sha256:<identity of the layer>
$ cwt context status
context layer: /home/me/.config/cwt/context
state: committed sha256:<identity of the layer>
package: amaru-treasury-internal-movement /home/me/rules-internal-movement sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae: there
vault: /home/me/signer.age addr1vx9aqvsf6gne2640jec828s25gzhk5wp2day8u24kf8mrsggdfy86
```

`context pin` without `--identity` records nothing: it shows what it read
and the command that pins it. Compare the identity with the one the
publisher of the package announced before you run that command.

After the commit, `sign` applies the pinned package without `--rules` being
given. A vault record names no signer: the vault to sign with is named as it
always is, by `--signing-key-vault`, `CWT_SIGNING_KEY_VAULT` or the
`signing-key-vault` key of the configuration file.

```sh
cwt sign bundle.json --signing-key-vault /home/me/signer.age
```

Before it asks for the passphrase it shows, after the `rule set:` line, the
line that says which layer is in use (and, right above the prompt, the
[block before you sign](bundle.md#what-is-shown-right-before-the-passphrase)):

```text
context: /home/me/.config/cwt/context sha256:<identity of the layer> committed
```

With no layer both commands print `context: none in use` in that place, and
behave otherwise as they would without this feature.

## The commands

| command | what it does |
| --- | --- |
| `cwt context init` | create the layer, with no package and no key |
| `cwt context pin DIR` | show a rule set package's identity; with `--identity`, pin it: once committed, only pinned packages are accepted |
| `cwt context vault VAULT ADDRESS` | record a vault's address and declare its payment key |
| `cwt context status` | what is committed, what changed, and whether each package is there |
| `cwt context commit` | make the layer as it stands the one `sign` uses |

None of them opens a vault, asks for a passphrase or reads a key. A refusal
ends with status 29 and one line on standard error. Nothing is changed by a
command that refuses, with one exception: when `context vault` cannot put
`self.ttl` back, the line says that it was changed.

A vault may be recorded once for each `--vault-identity LABEL`. Recording
another address for the same vault and label is refused. There is no command
that removes a pin or a record: edit the file and commit.

## The format, version 1

A layer holds two files, both required.

### context.json

```json
{
  "format": 1,
  "packages": [
    {
      "name": "internal-movement",
      "identity": "sha256:0000000000000000000000000000000000000000000000000000000000000000",
      "directory": "/home/me/rules-internal-movement"
    }
  ],
  "vaults": [
    {
      "vault": "/home/me/signer.age",
      "vaultIdentity": "work",
      "address": "addr_test1vz2xxh8kldpmj8pnkw90wx9gm3faq4z69vm4l8gw9593p8gg0unat"
    }
  ]
}
```

- `format`, `packages` and `vaults` are required. Any other `format` is
  refused.
- `packages`: `name`, `identity` and `directory`, all required. A name is
  given to one package only.
- `vaults`: `vault` and `address` are required, `vaultIdentity` is optional.
  A vault and label are given once. The address pays to a key: not a script,
  not a stake address, not a Byron address.
- Every path is absolute.
- `chainBackend` and `locknessAnchors` at the top level are reserved: they
  may hold anything and are not read.
- Any other key, at any level, is refused by name, and so is a key given
  twice.

### self.ttl

The signer's own keys, in the form of the
[local overlay](bundle.md#local-overlay) file and with the same refusals. It
may declare no key.

### Other files

`names.ttl` and `rules` are refused: this version does not read them, and a
newer `cwt` may. Any other file or directory is accepted and not used;
`status` and `commit` name it. A file among them is part of the identity.
Symbolic links, special files and names with characters that cannot be
printed are refused.

## The identity

The identity of a layer is `sha256:` and 64 lowercase hex digits, computed
from its files as the identity of a
[rule set package](https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/)
is: the sha256 of a listing with one line for each file, the sha256 of its
bytes, two spaces and its path, sorted by path. The layer is read once, and
the bytes that are identified are the bytes that are used.

## What is committed

`cwt context commit` writes the identity of the layer to the wallet
configuration file (`$XDG_CONFIG_HOME/cwt/config.yaml`, or the file named by
`--wallet-config`) as the key `context-identity`:

```yaml
context-identity: sha256:<identity of the layer>
```

That key is what `sign` believes. It has no flag and no variable.

A file counts as absent only when nothing has its name. A configuration
file, layer or baseline that is a symbolic link with no target, lies behind
one, or may not be examined is a refusal that names it.

`commit` keeps every other byte of the configuration file, comments
included. It creates the file when it is missing, and writes through a
symbolic link to its target. When it cannot write the file, or cannot add the
line without changing something else, it refuses and prints the line to add;
the earlier commit stays in force. A configuration file inside the layer is
refused. A configuration file with nothing in it, or with comments only, is
read by every command as an empty one.

Every file `cwt context` writes is written beside its target and renamed, so
an interrupted `commit` leaves either the earlier commit in force or the new
one.

### The baseline

To name the files that changed, `commit` also keeps the listing the identity
was computed from, in `context-baseline/<64 hex digits>` beside the
configuration file. It is `cwt`'s own state and no part of the format. A
baseline that does not match the identity in its name is refused. A missing
one matters only when the layer changed: the refusal then says that the
files cannot be named.

The directory of the baselines and the layer stay apart: `init` and `commit`
refuse a layer that is, holds or lies in it, by path or through a link.

## What sign and bundle check do with it

A layer, a package or a `--local-overlay` file that is not accepted is refused
before the bundle is read, and so before any key or passphrase. What needs the
opened key is refused after the passphrase, with nothing signed: a key that
`self.ttl` does not declare, when it declares any, and, as without a layer, a
key that is not the one a `--local-overlay` file declares. `sign` ends with
status 25 and `bundle check` with status 22.

| the layer | what happens |
| --- | --- |
| no directory at the default place and nothing committed | `context: none in use` |
| named by flag, variable or key, and not there | refused |
| committed, and not there | refused: restore it, or remove `context-identity` |
| never committed | refused: run `cwt context commit` |
| changed since the commit | refused, naming each added, changed and removed file |
| as committed | used |
| something that cannot be read, or a file the format refuses | refused, naming it |

`sign` also compares the vault with the address recorded for it. A record is
the vault's when its path is the one `context vault` would write for the
path given, and its label is the one `--vault-identity` gives.

A record matched before the prompt whose payment key is no signer of the
bundle is refused before the view, and before a passphrase is asked for or
read from the descriptor. Once the vault is open, a key that is not the
recorded one is refused before anything is signed. When no record was
matched before the prompt, the record of the path and of the label the vault
opened to is compared then, after the passphrase. Right above the prompt the
block [before you sign](bundle.md#what-is-shown-right-before-the-passphrase)
says which address is expected. `bundle check` opens no vault and compares
none. The two refusals read:

<!-- record-refusals -->
```text
cwt: No matching signer. No witness written. The address recorded for the vault unlisted.age, addr_test1vr0mwh3cjw00wree8ezhmqsrckrdwm260v9pfckxgh99ujqkx9e00 (unnamed), is not among the bundle's signers: check your role and the bundle with whoever sent it
cwt: The vault opened to another key than expected. No witness written. Expected addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck (unnamed), as your context layer records; the vault replaced.age holds addr_test1vqmpksym3td2dmfz4wh8jrwj7xf2jlwvrq75qzrmz7lk20gg5s467 (unnamed)
```

### Which package is applied

"Rules" below is the rules setting from any source: `--rules`, `CWT_RULES`
or the `rules` key. It may name a directory, or a pinned package by its name.
A pinned name wins over a directory spelled the same; `./name` is the
directory.

| committed pins | no rules | a pinned name | a directory with a pinned identity | an unpinned package | the pinned package changed or missing |
| --- | --- | --- | --- | --- | --- |
| none | `no rules applied` | read as a directory | read as a directory | applied, `identity not pinned` | |
| one | applied | applied | applied | refused | refused by name |
| several | refused, listing the pins | applied | applied | refused | refused by name when it is the one chosen |

With a package applied through a pin the `rule set:` line says
`identity matched`. `--rules-identity` still pins what `--rules` names, and
must hold beside the layer's pin; it never makes an unpinned package
acceptable to a layer that has pins.

### Your own keys

The statements of `self.ttl` reach the package's rules and the view, so a
rule that matches the label `signer.payer` finds your payer. With no package
they are not used.

On the view a name that `self.ttl` gives is marked `[mine]`, as a name from
`--local-overlay` is. The tab-separated rows of the asset flow keep the suffix
`[local]`.

Once the vault is open, the key must be one that `self.ttl` declares, when it
declares any. A package rule about the signer's own key therefore accepts any
committed own key, not only the one that signs.

### --local-overlay

The layer supersedes `--local-overlay`, which still works, with or without a
layer. When `self.ttl` declares a payment key, a `--local-overlay` file that
declares a key `self.ttl` does not is refused before the passphrase. A key
that both declare has the labels of both, each shown once.

## Moving a layer or a package

Paths in `context.json` are absolute, so a committed identity belongs to one
machine and one place. After moving a package, or on another machine, pin it
again and commit. After moving a layer, name the new directory with
`--context`, `CWT_CONTEXT` or the `context` key; a layer that changed on the
way has to be committed again.

## What the layer does not cover

- `sign-tx` and `send` do not read the layer.
- It does not protect against someone who can edit your files and run
  `cwt context commit`, or edit the configuration file.
- A record is matched by the path of the vault. A relative path, or one with
  `./`, is made absolute as `context vault` does, and matches. A link to the
  vault, or another path with `..` in it, does not match: nothing is
  expected of it.
