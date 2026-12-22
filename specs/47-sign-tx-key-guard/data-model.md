# Data model (#47)

- **SignTxOptions**: the key source (unchanged `SigningKeySource`), an
  optional expected key hash (exactly 28 bytes), and whether an unlisted key
  is allowed (flag present or not).
- **SignTxDecision**: either sign — plainly (required signer) or acknowledged
  (not a required signer, `--allow-unlisted-key` given) — or refuse, with the
  reason: expected hash mismatch (carrying both hashes) or not a required
  signer (carrying the key hash).
- Invariant: a mismatch refusal wins over every other input; "acknowledged"
  is reachable only with the flag; the decision depends only on the
  expected hash, the flag, the key hash and the required signers.
