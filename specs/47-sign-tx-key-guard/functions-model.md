# Functions model (#47)

- `decideSignTx :: Maybe ByteString -> Bool -> ByteString -> Set ByteString -> SignTxDecision`
  — arguments: `expectedKeyHash`, `allowUnlistedKey`, `keyHash`,
  `requiredSigners`. Pure; total over every input.
- `requiredSignerHashes :: ByteString -> Either String (Set ByteString)`
  — argument: `transactionBytes` (CBOR); the body's required signer key hashes.
- `runSignTx :: String -> SignTxOptions -> ExceptT String IO ()` — arguments:
  `invocation`, `options`; replaces `signTransaction`.
- `signTxOptionsParser :: Parser SignTxOptions` — replaces the bare
  `signingKeySourceParser` under `sign-tx`.
