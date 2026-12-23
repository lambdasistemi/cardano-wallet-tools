# Data — 83

- Signer read: a key, known; or a vault, its bytes accepted as a vault, locked.
- Expectation, of a vault: the recorded address; or unknown, with the labels
  under which the layer records the same path. Never two addresses.
- Vault refusal: not a vault; work factor above the limit; passphrase does not
  open; damaged after the file key was unwrapped; no signing key inside; and
  the identity refusals of today. The first two need no passphrase.
- Invariant: a signature implies that the opened key is a bundle signer, and
  equals the expectation of its path and label when there is one.
- Invariant: a refusal that needs no passphrase is made before one is asked.
