# FIDO2 hardware acceptance, 2026-12-15

The operator used a TOKEN2 FIDO2 Security Key (0024) on x86_64 Linux
with age 1.3.2 and age-plugin-fido2-hmac 0.5.0. The CLI was the Cabal
`-O0` build of the integration of `af4a901` with `cb9ba31`. Its SHA-256
was checked on both the build machine and the laptop.

```text
97037ea76303b9f1a2f77d491f6dd845008313f437930b24876ba1e72e94a625  cwt
CONTROL-SAME-TX
VAULT-600
LINE4-SAME-KEY
LINE5-SAME-TX
d71002dc56bf22d145dbb1ef6a2e69cedd737b77e64397e04db16a72bc3be31d  signed.hex
```

The vault was 544 bytes, mode 0600. Stock age recovered the same
`cborHex` as the test key. Both the plaintext control and the FIDO2
run matched all 464 bytes of `signed.expected.cbor.hex`. The token
unlocks the vault. The wallet signs the fixture locally. No transaction
was submitted. The checks used one authenticator. Multi-recipient and
rekey tests use the fake plugin.

## Repeat with the public test fixture

Use a fresh private directory with the three files from
`test/fixtures/vault/golden` and the candidate `cwt` on PATH. Use a
terminal for PIN and touch. During generation choose **yes** to require
a PIN for decryption and **no** for a separate identity. Only the
`age1fido2-hmac1…` form works here.

```bash
set -euo pipefail
umask 077
age-plugin-fido2-hmac -g > generate.txt
recipient=$(grep -oE 'age1fido2-hmac1[a-z0-9]+' generate.txt)
age-plugin-fido2-hmac -m > identity.txt
cwt sign-tx --signing-key payment.skey < unsigned.cbor.hex |
  cmp - signed.expected.cbor.hex
cwt vault create --fido2 --recipient "$recipient" \
  --signing-key payment.skey --out payment.vault
test "$(stat -c %a payment.vault)" = 600
age -d -i identity.txt payment.vault | jq -er .cborHex |
  cmp - <(jq -er .cborHex payment.skey)
cwt sign-tx --fido2-vault payment.vault --fido2-identity identity.txt \
  < unsigned.cbor.hex > signed.hex
cmp signed.hex signed.expected.cbor.hex
```

Remove the temporary test directory after comparing. Keep PINs and
generated identity material out of logs.
