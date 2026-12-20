{- |
Module      : Cardano.Wallet.Tools.Wallet.LedgerPinSpec
Description : cabal.project pins cardano-ledger-rdf at v0.6.1.1
License     : Apache-2.0

The signer view writes what the rule library's asset-flow view gives it,
so the pin of that library is part of what the view is. The pin is the
commit of the tag v0.6.1.1, with the hash nix checks the fetch against,
the two subdirectories the build uses, and a comment that names the tag.

The expected commit is the one the tag points at in the library's
repository (@git rev-parse v0.6.1.1^{commit}@, recorded in
@test/fixtures/signer-view/PROVENANCE.md@). A text check of the project
file is a lead, not the proof that the library moved: the donation row and
the flow of a mismatched datum, which v0.6.0.0 lacks, are.
-}
module Cardano.Wallet.Tools.Wallet.LedgerPinSpec (spec) where

import Data.List (isInfixOf, isPrefixOf)
import Test.Hspec

spec :: Spec
spec = describe "cabal.project pins cardano-ledger-rdf at v0.6.1.1" $ do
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
    says "  tag: 30654706a000005b4eb4e41007ddc6235aaa92f0"
    says
        "  --sha256: 0sgyam2v9ad578s12swjjxh83y71aywnk7in8lprjgpp76xlf47n"
    says "  subdir: tx-rdf-core tx-rdf-rules"
    it "names the tag in the comment above the stanza" $
        comment `shouldSatisfy` any (isInfixOf "v0.6.1.1")
    it "does not name the tag it moved from" $
        comment `shouldNotSatisfy` any (isInfixOf "v0.6.0.0")
