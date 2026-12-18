# Data — 40

| name | fields / form | invariant |
|---|---|---|
| rules setting | `Maybe FilePath`: a package directory | named by `--rules`, `CWT_RULES`, `rules` |
| identity setting | `Maybe PackageIdentity` (upstream type) | text form `sha256:<64 lowercase hex>`; requires the rules setting |
| loaded package | `RuleSetPackage` (upstream) | the only rule set value evaluation receives; pinned when the setting is present |
| package line | name, version, identity (rendered), vocabulary IRI and version | printed by `bundle check` on every loaded run |
| identity line | name, version, identity | printed in `sign`'s review before the signer is opened |
| package refusal line | package directory + `renderPackageRefusal` | one line; exit 22 check / 25 sign |

Removed: wallet `Manifest`, `Evidence` (replaced by upstream `EvidenceName`),
`RuleSetSources`, `RuleSet`, `RuleSetRefusal`, `maxSourceBytes`, wallet
`Overlay` compile.
