# Changelog

## [0.15.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.14.0...v0.15.0) (2026-12-24)


### Features

* **sign:** every address and key on the view has a name and says where it comes from ([a6b505c](https://github.com/lambdasistemi/cardano-wallet-tools/commit/a6b505c24f6afcbff198d2150c6c6cf6515d85ce))
* **sign:** every address and key on the view has a name and says where it comes from ([4f8e770](https://github.com/lambdasistemi/cardano-wallet-tools/commit/4f8e7708d2cc8e4223ed70d7c8e22c247d1a2960))
* **sign:** the view opens with the net flow by owner, the deadline and the network ([47d9687](https://github.com/lambdasistemi/cardano-wallet-tools/commit/47d9687355277d2fc8f1e9dde9633c238e93838c))


### Bug Fixes

* **release:** the DEB and the RPM install under /opt/cwt ([f08aed2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f08aed244d8fbb288362fe51519edf1fe0a387e8))
* **release:** the DEB and the RPM install under /opt/cwt, writable by root alone ([37b0892](https://github.com/lambdasistemi/cardano-wallet-tools/commit/37b0892ccba234836407a93ee49fe93a9ecf97dc))
* **vault:** leave no core dump once a passphrase is taken ([aec9b7c](https://github.com/lambdasistemi/cardano-wallet-tools/commit/aec9b7c9597f198d7adf6c8ba872c4ea2efefafd))
* **vault:** leave no core dump once a passphrase is taken ([114b72b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/114b72be6d8846a3e336d1a91997f59e4f78e318))
* **vault:** turn dumps off in every reader and before a vault is read ([ff4d938](https://github.com/lambdasistemi/cardano-wallet-tools/commit/ff4d9388e586b66e5866a91bef368b5315553613))

## [0.14.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.13.1...v0.14.0) (2026-12-22)


### ⚠ BREAKING CHANGES

* **sign-tx:** a key that is not among a transaction's required signers is refused unless --allow-unlisted-key is given
* **sign-tx:** a key that is not among a transaction's required signers is refused unless --allow-unlisted-key is given

### Features

* **sign-tx:** sign only with the key that was meant ([3f22c47](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3f22c475500ab0093d292696fed751faaba827ec))
* **sign-tx:** sign only with the key that was meant ([e530821](https://github.com/lambdasistemi/cardano-wallet-tools/commit/e5308212748f2aab20571e2ab98e73b06a41c7d1))


### Bug Fixes

* sign checks the opened key against the signers before signing ([396e0db](https://github.com/lambdasistemi/cardano-wallet-tools/commit/396e0dba7de3fdd9c2ad5ddc85437d9e99e89572))
* **sign:** output rows carry the overlay names input rows carry ([4769da7](https://github.com/lambdasistemi/cardano-wallet-tools/commit/4769da7ca44896a059e152f0aeb3d9a1e042f716))
* **sign:** output rows carry the overlay names input rows carry ([29b60d7](https://github.com/lambdasistemi/cardano-wallet-tools/commit/29b60d784052ee349c270c5137e2e57cc1e173fe))

## [0.13.1](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.13.0...v0.13.1) (2026-12-22)


### Bug Fixes

* **send:** a read that fails after the provider accepted is tried again ([978dc34](https://github.com/lambdasistemi/cardano-wallet-tools/commit/978dc34bcf4bcc4d0847674382d8e4e9b52f0a10))
* **submit:** a read that fails after the provider accepted is tried again ([16f9c77](https://github.com/lambdasistemi/cardano-wallet-tools/commit/16f9c7708a894e7b8162a28e5ff1a18a28c648ab)), closes [#111](https://github.com/lambdasistemi/cardano-wallet-tools/issues/111)
* **submit:** the stop for an accepted transaction says what is true ([8702083](https://github.com/lambdasistemi/cardano-wallet-tools/commit/870208324a985f2d0905970d84504278e8418a37)), closes [#111](https://github.com/lambdasistemi/cardano-wallet-tools/issues/111)
* **submit:** the wait for a sent transaction keeps one deadline ([14b9459](https://github.com/lambdasistemi/cardano-wallet-tools/commit/14b94596dd3a5fabf6cf9e20aea3482c172d4a54))

## [0.13.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.12.1...v0.13.0) (2026-12-22)


### Features

* **send:** the shortfall says how much sits in outputs send does not spend ([a9a6152](https://github.com/lambdasistemi/cardano-wallet-tools/commit/a9a61523d5e081b29402b4f2aa5a1242522ef972))
* **send:** the shortfall says how much sits in outputs send does not spend ([3c55f00](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3c55f00aa57c0e1df954134418b322b1e4ca2640))
* **submit:** set aside the witness files of a directory that do not fit the bundle ([3e85862](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3e858628602d86bca87c678cbe72b00182764b1f))
* **submit:** set aside the witness files of a directory that do not fit the bundle ([08a8f9b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/08a8f9bfcaba5fe3e4d00304392c91c8254560c2)), closes [#110](https://github.com/lambdasistemi/cardano-wallet-tools/issues/110)


### Bug Fixes

* **submit:** keep duplicate witnesses, set aside those of held transactions, name early ([332bf92](https://github.com/lambdasistemi/cardano-wallet-tools/commit/332bf92517d1ff407271ad416c586e052198a062))
* **submit:** refuse duplicate witnesses first, and set aside those of held transactions ([e938dc8](https://github.com/lambdasistemi/cardano-wallet-tools/commit/e938dc8869227db67180a9d9c5022e7491d40f30))

## [0.12.1](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.12.0...v0.12.1) (2026-12-21)


### Bug Fixes

* check and sign say which rules were applied ([030c964](https://github.com/lambdasistemi/cardano-wallet-tools/commit/030c964e8bc30673ec2147979643235cd3f31fc9))
* **send:** keep the signature of runSend and name the outputs a token is missing from ([f09aa42](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f09aa42313f9711bc64728cffe3dc4d8b758d565))
* **send:** send never spends an output carrying a reference script or a datum ([da3e203](https://github.com/lambdasistemi/cardano-wallet-tools/commit/da3e20395e4b82887a3a145adbe476510d52d875))
* **send:** send never spends an output carrying a reference script or a datum ([4710281](https://github.com/lambdasistemi/cardano-wallet-tools/commit/4710281a125b9cfab7a8e175c5aaf11a7ec90dc0))

## [0.12.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.11.0...v0.12.0) (2026-12-21)


### Features

* **submit:** submit prints a summary at a terminal ([2c26e17](https://github.com/lambdasistemi/cardano-wallet-tools/commit/2c26e174bfeb144224f42be954a7b5daacfa3c77))

## [0.11.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.10.0...v0.11.0) (2026-12-21)


### Features

* bundle check accepts --network-magic and refuses a bundle built for another magic ([aeb242f](https://github.com/lambdasistemi/cardano-wallet-tools/commit/aeb242f9797496798a782ead9e230f21f30724b0))
* send refuses a candidate bundle of the other network instead of falling back to version 1 ([ac20399](https://github.com/lambdasistemi/cardano-wallet-tools/commit/ac20399ce8d3fd6041c6bc11a107f7db5f855a96))
* **submit:** read the witnesses sign wrote beside the bundle ([6a84934](https://github.com/lambdasistemi/cardano-wallet-tools/commit/6a849344d271fe7bee643124bf0aae94ad13018f))
* **submit:** submit finds the witnesses sign wrote ([3e84f3e](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3e84f3eecfdeed8de58059d0842fdb83620b1190))
* the offline checks refuse an address of the other network ([220f118](https://github.com/lambdasistemi/cardano-wallet-tools/commit/220f1185e1a8ddae17e310a6253b55d31b6bd417))


### Bug Fixes

* a bundle's declared network must agree with its addresses ([80721b6](https://github.com/lambdasistemi/cardano-wallet-tools/commit/80721b618f346e5925aacaf3eae63571f027d918))
* a resolved input is judged for its network even when another reference of the bundle does not resolve ([0c111b0](https://github.com/lambdasistemi/cardano-wallet-tools/commit/0c111b02f3c5066fc90255d9299fc69c49de2358))
* **flake:** keep the test-only Singular input away from consumers ([712efe2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/712efe289dde90b264de138c61a55aebf9cb2ce7))

## [0.10.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.9.1...v0.10.0) (2026-12-21)


### Features

* **bundle:** bundle check joins the signer's own overlay ([8caa054](https://github.com/lambdasistemi/cardano-wallet-tools/commit/8caa05464baa06fd6858437af768c6535eeda214))
* **bundle:** bundle check names the signer's own overlay on standard error ([d833f85](https://github.com/lambdasistemi/cardano-wallet-tools/commit/d833f855dadb8a3ef1327fb44576c44132f2b78c))
* **bundle:** bundle check refuses an overlay that redefines or is malformed ([5822ccd](https://github.com/lambdasistemi/cardano-wallet-tools/commit/5822ccd0d57f833bed7c3673887d2e5e8a04bc4c))
* **bundle:** bundle check shows the payment keys the overlay declares ([3932655](https://github.com/lambdasistemi/cardano-wallet-tools/commit/39326557b3bd9bc7606fbf115ae414136d0e1500))
* **bundle:** bundle check takes the signer's own overlay ([0cf7f97](https://github.com/lambdasistemi/cardano-wallet-tools/commit/0cf7f97c82d1265cbb330930491f930ae44f9964))


### Bug Fixes

* **deps:** move to cardano-ledger-rdf v0.6.6.0 ([4f8d71b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/4f8d71b3a8d14fe6629c8267964608ebb2d8a29c))

## [0.9.1](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.9.0...v0.9.1) (2026-12-21)


### Bug Fixes

* a page lists the settings declared above its command and keeps the exit statuses ([eee8a8b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/eee8a8be9dc028cf05bad1d0b56c8c81e90b1454))
* the help of every command fits one screen ([819fcd7](https://github.com/lambdasistemi/cardano-wallet-tools/commit/819fcd72813846053fde6f3820ee538f23cdd402))
* the help of every command fits one screen ([3c5d4a2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3c5d4a2ebb5fff825d93ba3d0c08d959b7376210))

## [0.9.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.8.0...v0.9.0) (2026-12-21)


### Features

* the signer view shows each redeemer with what it drives and its typed fields ([f3b2d38](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f3b2d38c2e07c69717780f88db526e897a8575c2))
* the signer view shows each redeemer with what it drives and its typed fields ([900b542](https://github.com/lambdasistemi/cardano-wallet-tools/commit/900b542825290b699855f366f0f53a6a9dce173f))

## [0.8.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.7.0...v0.8.0) (2026-12-21)


### Features

* a signer's own overlay beside a pinned rule set package ([d6ff89d](https://github.com/lambdasistemi/cardano-wallet-tools/commit/d6ff89df8ec92a39bccb82e469afa840354c969f))
* cwt local-overlay writes the overlay of a signing key for sign ([733afb4](https://github.com/lambdasistemi/cardano-wallet-tools/commit/733afb4cc600e690fe22417d2b1eae40ba51c1b1))
* sign joins a signer's own overlay to the rule set package ([6a9544a](https://github.com/lambdasistemi/cardano-wallet-tools/commit/6a9544a935d53b3f90d18f5239cee01806d09ba6))
* sign refuses a local overlay that declares a payment key it does not sign with ([085378b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/085378be9079c875c4ef9e84bb0f4d7b98e3317d))
* sign refuses a local overlay that redefines a term of the package ([7009ffe](https://github.com/lambdasistemi/cardano-wallet-tools/commit/7009ffe3013d4b137eb729eb89c01a0f799cf2b0))
* the view names the signer's own overlay and marks its names ([56dd448](https://github.com/lambdasistemi/cardano-wallet-tools/commit/56dd448b99d6608ef41fba6afd8f60801c8802a2))


### Bug Fixes

* a statement about a package term is refused as a redefinition first ([9a8cee4](https://github.com/lambdasistemi/cardano-wallet-tools/commit/9a8cee431865e2033eb07821ad29dd4f0c9828c4))
* every payment key the local overlay declares must sign, whatever its node ([893898a](https://github.com/lambdasistemi/cardano-wallet-tools/commit/893898a29cd83ba55d7a44cdaaf6323d53b87d18))

## [0.7.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.6.0...v0.7.0) (2026-12-20)


### Features

* the signer view shows scripts, certificates and withdrawals ([44fc30e](https://github.com/lambdasistemi/cardano-wallet-tools/commit/44fc30e4e52f366f669937ecfdf2d447ed56ca5a))
* the signer view shows the treasury donation (cardano-ledger-rdf v0.6.1.1) ([c614c3e](https://github.com/lambdasistemi/cardano-wallet-tools/commit/c614c3ee166558d1e982d0eb329af041e49dfea4))
* the signer view shows the treasury donation line ([a8f3f95](https://github.com/lambdasistemi/cardano-wallet-tools/commit/a8f3f951440b8b71e86d00efc5fbdf8e530e251a))

## [0.6.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.5.0...v0.6.0) (2026-12-20)


### Features

* pin cardano-ledger-rdf v0.6.0.0, which reads sh:targetClass and || ([15a53bb](https://github.com/lambdasistemi/cardano-wallet-tools/commit/15a53bba6b79d0485bd633d74ce37d05cd09bf1c))
* rules may target classes and use || (cardano-ledger-rdf v0.6.0.0) ([f41b349](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f41b3498067135b232abe75968a14815d18d04d9))
* the signer view shows each output's datum ([dc41b28](https://github.com/lambdasistemi/cardano-wallet-tools/commit/dc41b28ff165f147a2de679dac9ed18ee93c314b))
* the signer view shows each output's datum ([f9a6868](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f9a68683f4619240d97e83e77e54261c7cea6ac1))


### Bug Fixes

* a datum line carries no tab, and each witness belongs to its own hash ([a18ceb2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/a18ceb268ade203ffe19dc4982e5d4f8947925aa))

## [0.5.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.4.0...v0.5.0) (2026-12-20)


### Features

* rules may check value conservation (cardano-ledger-rdf v0.5.2.0) ([bb6b48b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/bb6b48ba3d19701ecef816b974079b43894eb6dc))

## [0.4.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.3.0...v0.4.0) (2026-12-20)


### Features

* cwt reads rule set packages and pins their identity ([608e0f6](https://github.com/lambdasistemi/cardano-wallet-tools/commit/608e0f6666667c6d9158b86bb945f80036b84a73))
* cwt reads rule set packages and pins their identity ([0ff71a2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/0ff71a2d3ce2cfb865d6d9643d737f577093db04))
* the signer view shows metadata, signers, validity, collateral, references and redeemers ([35663b2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/35663b2399beab7ff9aebaae0b0ebd59888dc67e))
* the signer view shows metadata, signers, validity, collateral, references and redeemers ([6b27d20](https://github.com/lambdasistemi/cardano-wallet-tools/commit/6b27d2094e6fec7f10a6ef525a5752614438f811)), closes [#46](https://github.com/lambdasistemi/cardano-wallet-tools/issues/46)


### Bug Fixes

* bundle signers accept base addresses ([7ebd3a5](https://github.com/lambdasistemi/cardano-wallet-tools/commit/7ebd3a5fc645a932a393ef7480de22c6502c037f))
* bundle signers accept base addresses ([cf2a484](https://github.com/lambdasistemi/cardano-wallet-tools/commit/cf2a48408e50e77aab9935e973225862e0fea2f6)), closes [#43](https://github.com/lambdasistemi/cardano-wallet-tools/issues/43)

## [0.3.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.2.0...v0.3.0) (2026-12-18)


### Features

* bundle v2 carries the transactions that produced the inputs ([1ce6689](https://github.com/lambdasistemi/cardano-wallet-tools/commit/1ce66898048bf0f258930d8e2a85bb8ad4a442b1))
* bundle v2 carries the transactions that produced the inputs ([b3188dc](https://github.com/lambdasistemi/cardano-wallet-tools/commit/b3188dcd62f74a375cd3bc7a63e215156cb3f700))
* cwt sign and cwt bundle check refuse transactions that break the signer's rules ([3edaaf6](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3edaaf6fcae04b27bd36eaef04d2987ea34ae4a7))
* cwt sign and cwt bundle check refuse transactions that break the signer's rules ([012a3ca](https://github.com/lambdasistemi/cardano-wallet-tools/commit/012a3ca78ad2f82ba9f0318371264f7c78d1b322))

## [0.2.0](https://github.com/lambdasistemi/cardano-wallet-tools/compare/v0.1.0...v0.2.0) (2026-12-15)


### Features

* age vault signer — cwt vault seal + cwt sign --signing-key-vault ([c83ac54](https://github.com/lambdasistemi/cardano-wallet-tools/commit/c83ac54deed7e6aa384f552c8c239f0a5d71db45))
* attach cwt binaries for Linux and macOS to each release ([f0b2039](https://github.com/lambdasistemi/cardano-wallet-tools/commit/f0b2039da212c7191d37e5f48f0e9c038904a5a0))
* bootstrap wallet-core selection scaffold ([62a4008](https://github.com/lambdasistemi/cardano-wallet-tools/commit/62a4008858bd9998b8cb387a6af39365231e838d)), closes [#1](https://github.com/lambdasistemi/cardano-wallet-tools/issues/1)
* CLI scaffold — cwt binary, optparse-applicative, CBOR hex pipeline ([#12](https://github.com/lambdasistemi/cardano-wallet-tools/issues/12)) ([1f5e0fe](https://github.com/lambdasistemi/cardano-wallet-tools/commit/1f5e0feae91e521812e62999d2aa3c3b4ecb2aed)), closes [#10](https://github.com/lambdasistemi/cardano-wallet-tools/issues/10)
* create, address and sign BUNDLE, the offline wallet verbs ([#27](https://github.com/lambdasistemi/cardano-wallet-tools/issues/27)) ([0cf0b30](https://github.com/lambdasistemi/cardano-wallet-tools/commit/0cf0b307275b2906ff34639a48aa2af8b7491ec3))
* cwt sign — TextEnvelope ed25519 key → attach witness ([#13](https://github.com/lambdasistemi/cardano-wallet-tools/issues/13)) ([ddeebe2](https://github.com/lambdasistemi/cardano-wallet-tools/commit/ddeebe2433fa897d6d0495dd2d6ff1c4ef185a89)), closes [#11](https://github.com/lambdasistemi/cardano-wallet-tools/issues/11)
* ledger layer — bundle v1, offline checks, submit planner ([#24](https://github.com/lambdasistemi/cardano-wallet-tools/issues/24)) ([807a610](https://github.com/lambdasistemi/cardano-wallet-tools/commit/807a6103b59863cb0ddb3ec36b76131a7942ee8c))
* one wallet command tree, cwt on it, mountable unchanged ([cd71fbe](https://github.com/lambdasistemi/cardano-wallet-tools/commit/cd71fbe78ba68b4eb13982683f100d908d647abb))
* pay ada and tokens from the wallet with wallet send ([#29](https://github.com/lambdasistemi/cardano-wallet-tools/issues/29)) ([9a9d456](https://github.com/lambdasistemi/cardano-wallet-tools/commit/9a9d456ed093f373edcdb7034ed2fbfb5ae8cc3c))
* select payment inputs by every asset, with minimum ada, change and fee ([#29](https://github.com/lambdasistemi/cardano-wallet-tools/issues/29)) ([57361d8](https://github.com/lambdasistemi/cardano-wallet-tools/commit/57361d8c80c8b99387987bb5eafef69e6e3e0443))
* submit a signed bundle with recovery, and the devnet acceptance ([#27](https://github.com/lambdasistemi/cardano-wallet-tools/issues/27)) ([cefbdee](https://github.com/lambdasistemi/cardano-wallet-tools/commit/cefbdee95060331f459866bbde04aa591d87f60e))
* the wallet command tree as a public library, mounted by cwt ([#27](https://github.com/lambdasistemi/cardano-wallet-tools/issues/27)) ([3f4dede](https://github.com/lambdasistemi/cardano-wallet-tools/commit/3f4dede79731d3b3d1f691cb05f2d3ea15f4c241))
* vault v1 — cardano-cli key payload, exclusive 0600 create, passphrase from tty or fd ([#22](https://github.com/lambdasistemi/cardano-wallet-tools/issues/22)) ([d48385b](https://github.com/lambdasistemi/cardano-wallet-tools/commit/d48385b7bd7a1d395dff9f8cb07232633ddec5ff)), closes [#19](https://github.com/lambdasistemi/cardano-wallet-tools/issues/19)
* wallet send, a payment of ada and tokens ([#29](https://github.com/lambdasistemi/cardano-wallet-tools/issues/29)) ([e832003](https://github.com/lambdasistemi/cardano-wallet-tools/commit/e8320035144ce46394e04e6329d6306b2f4ff6cd))


### Bug Fixes

* check the macOS program at the path the Homebrew bundle makes ([480aeb4](https://github.com/lambdasistemi/cardano-wallet-tools/commit/480aeb4b3cb556b294728527bd25d171e831fd4a))
* keep the cabal file formatted and run CI on the release version sync ([c2729b3](https://github.com/lambdasistemi/cardano-wallet-tools/commit/c2729b326c7b02706050225b86385350e2ded4ad))
* release 0.2.0 with installable cwt ([811aa2a](https://github.com/lambdasistemi/cardano-wallet-tools/commit/811aa2a33048732162813b247b43afbd86d972f2))

## Changelog

## Unreleased

### Features

- Bootstrap repository scaffold: flake (haskell.nix, GHC 9.12.3),
  pure `wallet-core` selection algorithms (collateral + strategy),
  justfile / fourmolu / hlint, CI, mkdocs, and the project constitution
  capturing the trust-minimized resolution and collateral-selection
  design (#1).
