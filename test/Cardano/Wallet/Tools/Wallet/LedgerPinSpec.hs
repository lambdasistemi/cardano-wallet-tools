{- |
Module      : Cardano.Wallet.Tools.Wallet.LedgerPinSpec
Description : cabal.project pins cardano-ledger-rdf at v0.7.2.0
License     : Apache-2.0

The signer view writes what the rule library's asset-flow view gives it,
so the pin of that library is part of what the view is. The pin is the
commit of the tag v0.7.2.0, with the hash nix checks the fetch against,
the two subdirectories the build uses, and a comment that names the tag.

The expected commit is the one the tag points at in the library's
repository (@git rev-parse v0.7.2.0^{commit}@, recorded in
@test/fixtures/signer-view/PROVENANCE.md@). A text check of the project
file is a lead, not the proof that the library moved: a rule that reaches the
redeemer of a spent input by @cardano:redeemerFor@, which v0.6.2.0 lacks, and
fires on its violating examples, is.
-}
module Cardano.Wallet.Tools.Wallet.LedgerPinSpec (spec) where

import Cardano.Tx.RuleSet (checkPackageExamples, examplesHold)
import Data.List (isInfixOf, isPrefixOf)
import Support.Rules (fixtures, loaded)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = describe "cabal.project pins cardano-ledger-rdf at v0.7.2.0" $ do
    project <- runIO (lines <$> readFile "cabal.project")
    let location = "  location: https://github.com/lambdasistemi/cardano-ledger-rdf"
        pinned = takeWhile (/= "") (drop 1 (dropWhile (/= location) project))
        comment =
            takeWhile ("--" `isPrefixOf`)
                . drop 1
                . dropWhile (/= "source-repository-package")
                . reverse
                $ takeWhile (/= location) project
        says line =
            it ("pins " <> show line) $ pinned `shouldContain` [line]
    it "has one stanza for the library" $
        length (filter (== location) project) `shouldBe` 1
    says "  tag: 586593f3aa393deccb8798f84307b950378c4a4f"
    says
        "  --sha256: 19cbs780g8gb33z1cyj2rghwbqpvlywlxb3fz4g1cmifcxxbaxcc"
    says "  subdir: tx-rdf-core tx-rdf-rules"
    it "names the tag in the comment above the stanza" $
        comment `shouldSatisfy` any (isInfixOf "v0.7.2.0")
    it "does not name the tag it moved from" $
        comment `shouldNotSatisfy` any (isInfixOf "v0.7.1.0")
    it
        "reads the redeemer of a spent input by its link: the rule of the register advance fires on its violating examples"
        $ do
            package <- loaded (fixtures </> "packages" </> "register-advance")
            let outcomes = checkPackageExamples package
            length outcomes `shouldBe` 6
            outcomes `shouldSatisfy` examplesHold
