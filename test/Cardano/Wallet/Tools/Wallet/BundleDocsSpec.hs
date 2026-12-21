{- |
Module      : Cardano.Wallet.Tools.Wallet.BundleDocsSpec
Description : docs/bundle.md specifies bundle version 2
License     : Apache-2.0

The page states the key a version 2 bundle adds, the way a reference
resolves, every check name of the specification (listed once, in
"Support.Resolution"), the one supported era of a producer, how the
collateral-return position is handled, and what resolving offline does
not prove.
-}
module Cardano.Wallet.Tools.Wallet.BundleDocsSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.LocalOverlay (addOnlyRefusal, localMark, payerRefusal)
import Support.Resolution (checkName, producerChecks)
import Support.SignViewRedeemers (advanceView, recorded)
import Support.Wallet (Run (..), viaCwt)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec = do
    describe "docs/bundle.md specifies bundle version 2" $ do
        page <- runIO (readFile "docs/bundle.md")
        let says needle =
                it ("says " <> show needle) $
                    page `shouldSatisfy` isInfixOf needle
        forM_ producerChecks $ \name ->
            says ("`" <> checkName name <> "`")
        mapM_
            says
            [ "`producers`"
            , "version 2"
            , "Conway transactions only"
            , "chain inclusion"
            , "successful execution"
            , "current unspent status"
            , "network membership"
            , "stops the reading before these checks run"
            , "focus is producer evidence, not a signing target"
            , "Byron address: cannot enter the rule graph"
            , "`$this a cardano:Transaction`"
            ]
        -- the datum lines are described where the view is
        let viewSection =
                T.unpack . fst . T.breakOn "\n## Rules" . snd $
                    T.breakOn
                        "The view is computed from the decoded bodies"
                        (T.pack page)
            saysInView needle =
                it ("describes in the view section: " <> show needle) $
                    viewSection `shouldSatisfy` isInfixOf needle
        mapM_
            saysInView
            [ "`datum:`"
            , "`datum hash:`"
            , "`datum (from the witnesses):`"
            , "`datum does not match the blueprint of its script`"
            , "an inline datum"
            , "a datum given by hash"
            , "the witnesses carry"
            , "the names the blueprint gives"
            , "no line when an output has no datum"
            ]
        -- the donation is described where the view is
        mapM_
            saysInView
            [ "`donation N lovelace`"
            , "right after the fee line"
            , "treasury donation"
            , "leaves the transaction like the fee"
            , "does not add up a balance"
            ]
        -- the redeemer lines are described where the view is
        mapM_
            saysInView
            [ "each redeemer line names what the redeemer drives"
            , "a redeemer line says `unresolved`"
            , "the kind of the certificate"
            , "the voter"
            , "typed by the names the blueprint gives its fields"
            , "`redeemer does not match the blueprint of its script`"
            , "identical to what it was without a rule set"
            ]
        it
            "shows redeemer lines that are what the view writes for the recorded checkpoint advance"
            $ do
                tx <- recorded "examples/keep-pays-the-payee.hex"
                view <- advanceView tx
                let section = snd (T.breakOn "<!-- redeemer-example -->" (T.pack page))
                    documented =
                        lines
                            . T.unpack
                            . fst
                            . T.breakOn "```"
                            . T.drop (T.length "<!-- redeemer-example -->\n```text\n")
                            $ section
                length documented `shouldSatisfy` (>= 2)
                forM_ documented $ \l -> view `shouldContain` [l]

    describe "docs/bundle.md names the constructs a rule may use" $ do
        page <- runIO (readFile "docs/bundle.md")
        forM_
            [ "`SELECT DISTINCT`"
            , "`SUM`"
            , "`GROUP BY`"
            , "subqueries"
            , "integer expressions"
            , "value conservation"
            , "value-conservation.shacl.ttl"
            , "`sh:targetClass`"
            , "`||`"
            ]
            $ \needle ->
                it ("says " <> show needle) $
                    page `shouldSatisfy` isInfixOf needle
        it "no longer says the loader reads no sh:targetClass" $
            page `shouldNotSatisfy` isInfixOf "reads no `sh:targetClass`"

    describe
        "docs/bundle.md describes the scripts, certificates and withdrawals of the view"
        $ do
            page <- runIO (readFile "docs/bundle.md")
            forM_
                [ "`reference script`"
                , "`witness scripts`"
                , "`certificates`"
                , "`withdrawals`"
                , "native, Plutus V1, V2 or V3"
                , "in the order of the body"
                , "the deposit or refund"
                , "stated as `none`"
                ]
                $ \needle ->
                    it ("says " <> show needle) $
                        page `shouldSatisfy` isInfixOf needle

    describe "docs/bundle.md documents the signer's own overlay" $ do
        page <- runIO (readFile "docs/bundle.md")
        forM_
            [ "`--local-overlay`"
            , "`cwt local-overlay`"
            , "`CWT_LOCAL_OVERLAY`"
            , "`signer.payer`"
            , "`PaymentKey`"
            , "adds only"
            , addOnlyRefusal
            , payerRefusal
            , "`" <> dropWhile (== ' ') localMark <> "`"
            , "does not change the identity"
            ]
            $ \needle ->
                it ("says " <> show needle) $
                    page `shouldSatisfy` isInfixOf needle
        it
            "shows an example that is what the command writes for the key it names"
            $ do
                let key = "test/fixtures/vault/payment.skey"
                    section = snd (T.breakOn "\n## Local overlay" (T.pack page))
                    documented =
                        T.unpack
                            . fst
                            . T.breakOn "```"
                            . T.drop (T.length "```turtle\n")
                            . snd
                            $ T.breakOn "```turtle\n" section
                run <-
                    viaCwt
                        ["local-overlay", "--signing-key", key, "--network-magic", "42"]
                        ""
                runExit run `shouldBe` ExitSuccess
                documented `shouldBe` runOut run
