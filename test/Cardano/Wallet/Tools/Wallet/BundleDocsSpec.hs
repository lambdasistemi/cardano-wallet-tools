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
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf)
import Data.Text qualified as T
import Support.LocalOverlay
    ( addOnlyRefusal
    , applicationPackage
    , localMark
    , overlayFor
    , payerRefusal
    , writeLocal
    )
import Support.Resolution (checkName, producerChecks)
import Support.RuleRuns (viaCwtEnv, withStage)
import Support.Rules (atScript, noDatum)
import Support.SignView (sectionOf)
import Support.SignViewRedeemers
    ( advanceBlock
    , mismatchedAdvance
    , recorded
    )
import Support.Wallet (Run (..), viaCwt)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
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
            [ "### Names on the view"
            , "marked `[mine]`"
            , "A name is the claim of the file it comes from"
            , "not its stake part"
            , "The signer list is the bundle's own claim"
            , "look alike"
            , "`datum:`"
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
            [ "`donation N ADA`"
            , "right after the fee line"
            , "treasury donation"
            , "leaves the transaction like the fee"
            ]
        -- the first lines are described where the view is, with what they
        -- are computed from and what they do not prove
        mapM_
            saysInView
            [ "`network: Mainnet · real ADA`"
            , "only by the magic the bundle declares"
            , "`net flow by owner:`"
            , "from the decoded body and the outputs"
            , "`(fee payer)`"
            , "`does not balance:"
            , "cannot be computed"
            , "`valid from:`"
            , "`valid until:`"
            , "neither the name nor a decimal scale is verified"
            , "one second"
            , "takes the collateral instead"
            , "written as UTF-8"
            , "keep raw lovelace"
            ]
        it "no longer says the view adds up no balance" $
            viewSection
                `shouldNotSatisfy` isInfixOf "does not add up a balance"
        -- the redeemer lines are described where the view is
        mapM_
            saysInView
            [ "each redeemer line names what the redeemer drives"
            , "a redeemer line says `unresolved`"
            , "the kind of the certificate"
            , "the voter"
            , "typed by the names the blueprint gives its fields"
            , "`redeemer does not match the blueprint of its script`"
            , "Without a rule set a redeemer line names nothing"
            ]
        let documentedBlock marker =
                lines
                    . T.unpack
                    . fst
                    . T.breakOn "```"
                    . T.drop (T.length (marker <> "\n```text\n"))
                    . snd
                    . T.breakOn marker
                    $ T.pack page
        it
            "documents, as the whole of an example, the redeemer section the view writes for the recorded checkpoint advance"
            $ do
                tx <- recorded "examples/keep-pays-the-payee.hex"
                block <- advanceBlock tx
                documentedBlock "<!-- redeemer-example -->"
                    `shouldBe` sectionOf "redeemers" block
        it
            "documents, as the whole of an example, the redeemer section of an advance the blueprint does not decode"
            $ do
                tx <- recorded "examples/keep-pays-the-payee.hex"
                block <- advanceBlock (mismatchedAdvance tx)
                documentedBlock "<!-- redeemer-mismatch-example -->"
                    `shouldBe` sectionOf "redeemers" block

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

    describe "the documentation lists the overlay of bundle check" $ do
        page <- runIO (readFile "docs/bundle.md")
        wallet <- runIO (readFile "docs/wallet.md")
        let afterHeading =
                T.drop (T.length "\n## Local overlay")
                    . snd
                    $ T.breakOn "\n## Local overlay" (T.pack page)
            -- the section ends at the next heading of its level
            section = T.unpack (fst (T.breakOn "\n## " afterHeading))
            checkPage =
                T.unpack
                    . fst
                    . T.breakOn "\n## `cwt create`"
                    . snd
                    $ T.breakOn "\n## `cwt bundle check`" (T.pack wallet)
        forM_
            [ "`bundle check`"
            , "local overlay: <path> sha256:<64 hex digits>"
            , "local overlay: the payment key <hex> (<labels>) is checked when signing"
            , "are shown and are checked when signing"
            , "status of `bundle check` refusing, 22"
            ]
            $ \needle ->
                it
                    ("the Local overlay section of docs/bundle.md says " <> show needle)
                    $ section `shouldSatisfy` isInfixOf needle
        it
            "the Local overlay section gives the refusal of a malformed overlay in the form the program prints, not the form of a redefinition"
            $ withStage [atScript 1 noDatum]
            $ \dir -> do
                rules <- applicationPackage dir
                local <-
                    writeLocal dir "local.ttl" $
                        overlayFor "mine" "PaymentKey" (BS.pack [1, 2, 3])
                run <-
                    viaCwtEnv
                        []
                        [ "bundle"
                        , "check"
                        , dir </> "bundle.json"
                        , "--rules"
                        , rules
                        , "--local-overlay"
                        , local
                        ]
                let printed =
                        [ T.pack l
                        | l <- lines (runErr run)
                        , "local overlay refused: " `isPrefixOf` l
                        ]
                    -- the form: the file, the leaf type and the bytes vary
                    form =
                        T.replace (T.pack local) "<file>"
                            . T.replace "PaymentKey" "<leaf type>"
                            . T.replace "010203" "<hex>"
                length printed `shouldBe` 1
                map form printed
                    `shouldBe` [ "local overlay refused: <file>: the <leaf type> bytes \"<hex>\" are not the lowercase hex of that identifier"
                               ]
                forM_ (map form printed) $ \line ->
                    T.pack section `shouldSatisfy` T.isInfixOf line
        forM_
            [ "--local-overlay FILE"
            , "`CWT_LOCAL_OVERLAY`"
            , "are shown and are checked when signing"
            ]
            $ \needle ->
                it
                    ("the section of bundle check in docs/wallet.md says " <> show needle)
                    $ checkPage `shouldSatisfy` isInfixOf needle
