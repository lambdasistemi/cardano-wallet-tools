# Functions — 83 (new or changed, exported; names may be refined, meanings not)

- `inspectVault :: ByteString -> Either VaultRefusal ()` — what the bytes show
  without a passphrase.
- `openVaultIdentity` keeps its type; its refusals are the finer ones.
- `readSigner :: Resolved -> IO (Either Text SignerRead)` and
  `unlockSigner :: Text -> SignerRead -> IO (Either Text (OpenedKey, SignerUsed))`,
  the text being the prompt; `openSigner` is the two with today's prompt.
- `expectationOf :: [VaultRecord] -> FilePath -> Maybe Text -> Expectation` —
  absolute path and label.
- `beforeSigning :: Facts -> [Text]` and `signingPrompt :: Facts -> Text`.
- `runSignWith` keeps its type.
