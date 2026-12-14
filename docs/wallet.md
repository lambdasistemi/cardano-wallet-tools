# Wallet commands

Every block is the help page of the command, as the program prints it.

## `cwt`

```text
Usage: cwt [--wallet-config FILE_PATH] COMMAND

Cardano wallet operator: keep a signing key in an age vault, check and sign

Available settings:
  Show this help text
  switch: -h|--help

  Wallet configuration file (default: $XDG_CONFIG_HOME/cwt/config.yaml)
  option: --wallet-config FILE_PATH
  env: CWT_CONFIG_FILE FILE_PATH

Available commands:
  seal      Encrypt a signing key into an age scrypt vault
  sign-tx   Attach a vkey witness to a transaction: CBOR hex on stdin, signed hex on stdout
  bundle    Inspect bundles of unsigned transactions

```

## `cwt seal`

```text
Usage: cwt seal --signing-key FILE --out FILE [--passphrase-fd N] [--work-factor N]

Encrypt a signing key into an age scrypt vault

Available settings:
  Show this help text
  switch: -h|--help

  Plaintext cardano-cli signing key to seal
  option: --signing-key FILE
  env: CWT_SIGNING_KEY FILE
  config:
    signing-key: # or null
      <string>

  Vault file to create; it must not exist
  option: --out FILE
  example: payment.age

  Read the passphrase from the inherited descriptor N (default: ask on /dev/tty)
  option: --passphrase-fd N

  Scrypt work factor, 1 to the cap
  option: --work-factor N
  env: CWT_WORK_FACTOR N
  config:
    work-factor: # or null
      <integer>
  default: 18

```

Example:

```sh
cwt seal --signing-key payment.skey --out payment.age
```

## `cwt sign-tx`

```text
Usage: cwt sign-tx [--signing-key-vault FILE [--passphrase-fd N] [--vault-identity LABEL] | --signing-key FILE]

Attach a vkey witness to a transaction: CBOR hex on stdin, signed hex on stdout

Available settings:
  Show this help text
  switch: -h|--help

  Age vault holding the signing key
  option: --signing-key-vault FILE
  env: CWT_SIGNING_KEY_VAULT FILE
  config:
    signing-key-vault: # or null
      <string>

  Read the passphrase from the inherited descriptor N (default: ask on /dev/tty)
  option: --passphrase-fd N

  Identity to sign with, in a vault holding several
  option: --vault-identity LABEL
  env: CWT_VAULT_IDENTITY LABEL
  config:
    vault-identity: # or null
      <string>

  Plaintext cardano-cli signing key (a key not kept in a vault)
  option: --signing-key FILE
  env: CWT_SIGNING_KEY FILE
  config:
    signing-key: # or null
      <string>

```

Example:

```sh
cwt sign-tx --signing-key-vault payment.age < tx.hex > signed.hex
```

## `cwt bundle`

```text
Usage: cwt bundle COMMAND

Inspect bundles of unsigned transactions

Available settings:
  Show this help text
  switch: -h|--help

Available commands:
  check   Run the offline checks of a bundle v1 file: no network, no key

```

## `cwt bundle check`

```text
Usage: cwt bundle check FILE

Run the offline checks of a bundle v1 file: no network, no key

Available settings:
  Show this help text
  switch: -h|--help

  Path to a bundle v1 JSON file
  argument: FILE
  env: CWT_BUNDLE FILE
  config:
    bundle: # or null
      <string>

```

Example:

```sh
cwt bundle check bundle.json
```

## Exit statuses

| status | meaning |
|---|---|
| 0 | the command did what it was asked |
| 1 | the command line could not be read: opt-env-conf's own message on standard error, nothing done |
| 20 | seal refused: no vault was created |
| 21 | sign-tx refused: no signed transaction was written |
| 22 | bundle check refused: the file could not be read, or a check failed; one line per failure on standard error |

