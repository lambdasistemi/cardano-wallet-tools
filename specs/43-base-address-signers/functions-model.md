# Functions — 43

| function | arguments | result | constraint |
|---|---|---|---|
| `addressOfText` (Bundle, changed body only) | `fieldName :: String`, `spelling :: Text` | `Either BundleRefusal Addr` | accepts spellings over 90 characters; same refusal on a bad checksum, bad data part or undecodable address |

No signature changes.
