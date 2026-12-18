{- |
Module      : Cardano.Wallet.Tools.Wallet.RulesSpec
Description : sign and bundle check apply the signer's rule set
License     : Apache-2.0

The programs are run as processes on a bundle, a vault and a rule set
written for the run. The transactions are built with the ledger, the
rule messages are read from the shape files and the asset-flow rows come
from the graph library's own renderer, so nothing expected here is typed
beside the assertion. The unit check runs inside the Nix build sandbox,
which has no network: every path here runs offline.
-}
module Cardano.Wallet.Tools.Wallet.RulesSpec (spec) where

import Cardano.Tx.Shacl (Bound (..), boundName)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , encodeBundle
    )
import Cardano.Wallet.Tools.Wallet
    ( WalletMount (..)
    , defaultWalletMount
    )
import Control.Monad (forM, forM_)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as T
import Support.Ledger
import Support.Offline
import Support.Rules
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , listDirectory
    , removeFile
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Hspec

-- | A directory with a bundle of the transactions and a vault of its key.
withStage :: [ConwayTx] -> (FilePath -> IO a) -> IO a
withStage txs action = withTempDir "rules" $ \dir -> do
    writeBundle dir txs
    writeVaultOf (dir </> "fixed.age") fixedKey
    BS.writeFile (dir </> "fixed.skey") (skeyEnvelope fixedKey)
    action dir

writeBundle :: FilePath -> [ConwayTx] -> IO ()
writeBundle dir =
    BS.writeFile (dir </> "bundle.json") . encodeBundle . bundleOf

-- | Three transactions, the last one breaking the payment rule.
lastBreaks :: [ConwayTx]
lastBreaks = [paying 1 20_000_000, paying 2 30_000_000, paying 3 5_000_000]

-- | Three transactions that keep the payment rule.
allKeep :: [ConwayTx]
allKeep = [paying 1 20_000_000, paying 2 30_000_000, paying 3 40_000_000]

vaultArgs :: FilePath -> [String]
vaultArgs dir =
    ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "3"]

keyFileArgs :: FilePath -> [String]
keyFileArgs dir = ["--signing-key", dir </> "fixed.skey"]

-- | @cwt sign@ on the stage, with a passphrase on descriptor 3.
signWith
    :: [(String, String)] -> FilePath -> [String] -> [String] -> IO Run
signWith environment dir signer extra = do
    secret <- passphraseFile dir secretText
    cwtWith
        environment
        secret
        (["sign", dir </> "bundle.json"] <> signer <> extra)

-- | @cwt sign@ with the vault, the rule set in the environment.
signRules :: FilePath -> FilePath -> IO Run
signRules rules dir = signWith [("CWT_RULES", rules)] dir (vaultArgs dir) []

checkRules :: FilePath -> FilePath -> IO Run
checkRules rules dir =
    viaCwtEnv
        [("CWT_RULES", rules)]
        ["bundle", "check", dir </> "bundle.json"]

viaCwtEnv :: [(String, String)] -> [String] -> IO Run
viaCwtEnv environment args = invokeEnv Cwt environment args ""

witnesses :: FilePath -> IO [FilePath]
witnesses dir = filter (".witness" `isSuffixOf`) <$> listDirectory dir

-- | A refusal of @sign@: status 25, nothing printed, no witness.
refusedToSign :: FilePath -> Run -> Expectation
refusedToSign dir run = do
    runExit run `shouldBe` ExitFailure 25
    runOut run `shouldBe` ""
    witnesses dir `shouldReturn` []

refusedByCheck :: Run -> Expectation
refusedByCheck run = do
    runExit run `shouldBe` ExitFailure 22
    runOut run `shouldBe` ""

signed :: FilePath -> Int -> Run -> Expectation
signed dir count run = do
    (runExit run, runErr run)
        `shouldSatisfy` (\(e, _) -> e == ExitSuccess)
    length (lines (runOut run)) `shouldBe` count
    length <$> witnesses dir `shouldReturn` count

-- | The lines of a run's standard error that carry every piece.
linesWith :: [String] -> Run -> [String]
linesWith pieces run =
    filter
        (\line -> all (`isInfixOf` line) pieces)
        (lines (runErr run))

-- | The lines of a signer's view of the transaction with that identity.
viewOf :: ConwayTx -> Run -> [String]
viewOf tx run =
    case dropWhile (not . isHeader) (lines (runErr run)) of
        header : rest -> header : takeWhile ("  " `isPrefixOf`) rest
        [] -> []
  where
    isHeader line =
        "transaction " `isPrefixOf` line
            && hexOf (identityOf tx) `isInfixOf` line

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.Rules: sign and bundle check apply the signer's rules"
        $ do
            lastViolation
            nothingOpened
            sameInCheck
            resolvedInputs
            typedDatums
            refusedRuleSets
            bounded
            withoutRules
            bundleKeys
            mounted
            settingSources
            assetFlow
            documented

lastViolation :: Spec
lastViolation =
    describe
        "a violation in the last transaction is refused with the rule's message"
        $ do
            forM_ [("vault", vaultArgs), ("plain key file", keyFileArgs)] $
                \(label, signer) ->
                    it ("on the " <> label <> " path, with no witness for any") $
                        withStage lastBreaks $ \dir -> do
                            rules <- writeRuleSet (dir </> "set") paymentRules
                            message <- messageFragments "shapes/payment-minimum.shacl.ttl"
                            shape <- shapeIri "shapes/payment-minimum.shacl.ttl"
                            run <-
                                signWith [("CWT_RULES", rules)] dir (signer dir) []
                            refusedToSign dir run
                            let bad = hexOf (identityOf (lastBreaks !! 2))
                            linesWith
                                (["violation", bad, shape, "urn:cardano:tx:" <> bad] <> message)
                                run
                                `shouldSatisfy` (not . null)
                            forM_ (take 2 lastBreaks) $ \tx ->
                                linesWith ["violation", hexOf (identityOf tx)] run
                                    `shouldBe` []
            it "the same rules sign a bundle that keeps them" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    signRules rules dir >>= signed dir 3
            it "reports every violation of every transaction"
                $ withStage
                    [ paying 1 5_000_000
                    , paying 2 20_000_000
                    , payingTwice 3 4_000_000 6_000_000
                    ]
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    message <- messageFragments "shapes/payment-minimum.shacl.ttl"
                    run <- signRules rules dir
                    refusedToSign dir run
                    let count tx =
                            length
                                (linesWith ("violation" : hexOf (identityOf tx) : message) run)
                    map
                        count
                        [ paying 1 5_000_000
                        , paying 2 20_000_000
                        , payingTwice 3 4_000_000 6_000_000
                        ]
                        `shouldBe` [1, 0, 2]
            it "is refused the same with the rule set given by --rules" $
                withStage lastBreaks $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    run <- signWith [] dir (vaultArgs dir) ["--rules", rules]
                    refusedToSign dir run
                    linesWith ["violation"] run `shouldSatisfy` (not . null)
            it "shows warnings and information and still signs" $
                withStage allKeep $ \dir -> do
                    rules <-
                        writeRuleSet
                            (dir </> "set")
                            noRules{specShapes = ["notices/notices.shacl.ttl"]}
                    run <- signRules rules dir
                    signed dir 3 run
                    linesWith ["warning notice:"] run
                        `shouldSatisfy` ((== 3) . length)
                    linesWith ["information notice:"] run
                        `shouldSatisfy` ((== 3) . length)
                    check <- checkRules rules dir
                    runExit check `shouldBe` ExitSuccess
                    runOut check `shouldSatisfy` isPrefixOf "ok: transactions=3 "
                    linesWith ["warning notice:"] check
                        `shouldSatisfy` ((== 3) . length)
            it "joins the operator's overlay with the transaction" $
                withStage [paying 1 20_000_000, atScript 2 noDatum] $ \dir -> do
                    rules <-
                        writeRuleSet
                            (dir </> "set")
                            noRules
                                { specShapes = ["destination/frozen-destination.shacl.ttl"]
                                , specEvidence = ["overlay"]
                                , specOverlay = Just "overlay/operator.ttl"
                                }
                    message <- messageFragments "destination/frozen-destination.shacl.ttl"
                    run <- signRules rules dir
                    refusedToSign dir run
                    linesWith
                        ("violation" : hexOf (identityOf (atScript 2 noDatum)) : message)
                        run
                        `shouldSatisfy` ((== 1) . length)
            it "keeps a result on one line, whatever its message holds" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") noRules
                    writeFile
                        (dir </> "set" </> "shapes" </> "escape.shacl.ttl")
                        ( unlines
                            [ "@prefix sh: <http://www.w3.org/ns/shacl#> ."
                            , "@prefix w: <https://example.test/rules/escape#> ."
                            , "w:escape a sh:NodeShape ;"
                            , "  sh:targetSubjectsOf <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#hasFee> ;"
                            , "  sh:sparql [ sh:message \"first\\nsecond\\u001b[2Jthird\" ;"
                            , "    sh:select \"SELECT $this WHERE { $this <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#hasFee> ?fee . }\" ] ."
                            ]
                        )
                    run <- signRules rules dir
                    refusedToSign dir run
                    linesWith ["violation", "first second [2Jthird"] run
                        `shouldSatisfy` ((== 3) . length)
                    runErr run `shouldSatisfy` notElem '\ESC'

nothingOpened :: Spec
nothingOpened =
    describe "nothing is opened when rules or evidence refuse" $ do
        forM_
            [
                ( "the passphrase is not asked for"
                , \dir ->
                    [ "--signing-key-vault"
                    , dir </> "fixed.age"
                    , "--passphrase-fd"
                    , "900"
                    ]
                , "cannot read the passphrase from descriptor 900"
                )
            ,
                ( "the vault file is not read"
                , \dir ->
                    [ "--signing-key-vault"
                    , dir </> "no-such.age"
                    , "--passphrase-fd"
                    , "900"
                    ]
                , "cannot read the vault file"
                )
            ,
                ( "the key file is not read"
                , \dir -> ["--signing-key", dir </> "no-such.skey"]
                , "cannot read the signing key file"
                )
            ]
            $ \(label, signer, opening) -> do
                it (label <> ": the rule's refusal, not the signer's") $
                    withStage lastBreaks $ \dir -> do
                        rules <- writeRuleSet (dir </> "set") paymentRules
                        run <-
                            signWith [("CWT_RULES", rules)] dir (signer dir) []
                        refusedToSign dir run
                        linesWith ["violation"] run `shouldSatisfy` (not . null)
                        runErr run `shouldSatisfy` (not . isInfixOf opening)
                        -- the control: the same signer is read when nothing refuses
                        writeBundle dir allKeep
                        control <-
                            signWith [("CWT_RULES", rules)] dir (signer dir) []
                        runErr control `shouldSatisfy` isInfixOf opening
        it "evidence refusal comes before the vault too" $
            withStage allKeep $ \dir -> do
                rules <-
                    writeRuleSet
                        (dir </> "set")
                        paymentRules{specEvidence = ["resolved-inputs"]}
                run <-
                    signWith
                        [("CWT_RULES", rules)]
                        dir
                        ["--signing-key-vault", dir </> "no-such.age"]
                        []
                refusedToSign dir run
                runErr run `shouldSatisfy` isInfixOf "resolved-inputs"
                runErr run `shouldSatisfy` (not . isInfixOf "vault")
        it "a rule set that is refused comes before the bundle is read" $
            withStage allKeep $ \dir -> do
                -- neither file is there: the one refused is the first read
                removeFile (dir </> "bundle.json")
                sign <- signRules (dir </> "no-such-rules.json") dir
                refusedToSign dir sign
                check <- checkRules (dir </> "no-such-rules.json") dir
                refusedByCheck check
                forM_ [sign, check] $ \run -> do
                    runErr run `shouldSatisfy` isInfixOf "no-such-rules.json"
                    runErr run `shouldSatisfy` (not . isInfixOf "bundle.json")
        it "the bundle's own checks come before evidence and rules" $
            withStage lastBreaks $ \dir -> do
                rules <-
                    writeRuleSet
                        (dir </> "set")
                        paymentRules{specEvidence = ["resolved-inputs"]}
                let honest = bundleOf lastBreaks
                    one :| rest = bundleTransactions honest
                    wrong =
                        one{bundleTxIdentity = flippedIdentity (bundleTxIdentity one)}
                BS.writeFile (dir </> "bundle.json") $
                    encodeBundle honest{bundleTransactions = wrong :| rest}
                run <- signRules rules dir
                refusedToSign dir run
                runErr run `shouldSatisfy` isInfixOf "recorded identity"
                runErr run `shouldSatisfy` (not . isInfixOf "resolved-inputs")
                runErr run `shouldSatisfy` (not . isInfixOf "violation")
        it "evidence comes before the rules" $
            withStage lastBreaks $ \dir -> do
                rules <-
                    writeRuleSet
                        (dir </> "set")
                        paymentRules{specEvidence = ["resolved-inputs"]}
                run <- signRules rules dir
                refusedToSign dir run
                runErr run `shouldSatisfy` isInfixOf "resolved-inputs"
                runErr run `shouldSatisfy` (not . isInfixOf "violation")
        it "a network mismatch says the rules were not evaluated" $
            withStage lastBreaks $ \dir -> do
                rules <- writeRuleSet (dir </> "set") paymentRules
                let other = ["--network-magic", "764824073"]
                run <-
                    signWith [("CWT_RULES", rules)] dir (keyFileArgs dir) other
                refusedToSign dir run
                linesWith ["network magic", "rules not evaluated"] run
                    `shouldSatisfy` (not . null)
                plain <- signWith [] dir (keyFileArgs dir) other
                refusedToSign dir plain
                runErr plain `shouldSatisfy` isInfixOf "network magic"
                runErr plain `shouldSatisfy` (not . isInfixOf "rules")

sameInCheck :: Spec
sameInCheck =
    describe "bundle check reports the same violation" $ do
        it "with status 22 and the lines sign gives" $
            withStage lastBreaks $ \dir -> do
                rules <- writeRuleSet (dir </> "set") paymentRules
                sign <- signRules rules dir
                check <- checkRules rules dir
                refusedByCheck check
                let violations run =
                        sort
                            [ drop (length line - length rest) line
                            | line <- linesWith ["violation"] run
                            , let rest = dropWhile (/= 'v') line
                            ]
                violations check `shouldSatisfy` ((== 1) . length)
                violations check `shouldBe` violations sign
        it "and succeeds on the same rules when the bundle keeps them" $
            withStage allKeep $ \dir -> do
                rules <- writeRuleSet (dir </> "set") paymentRules
                check <- checkRules rules dir
                runExit check `shouldBe` ExitSuccess
                runErr check `shouldBe` ""
                runOut check `shouldSatisfy` isPrefixOf "ok: transactions=3 "

resolvedInputs :: Spec
resolvedInputs =
    describe
        "a profile requiring resolved-inputs refuses a version 1 bundle"
        $ do
            it "by name, in sign and in bundle check" $
                withStage allKeep $ \dir -> do
                    rules <-
                        writeRuleSet
                            (dir </> "set")
                            paymentRules{specEvidence = ["resolved-inputs"]}
                    sign <- signRules rules dir
                    refusedToSign dir sign
                    linesWith ["resolved-inputs", "version 1"] sign
                        `shouldSatisfy` (not . null)
                    check <- checkRules rules dir
                    refusedByCheck check
                    linesWith ["resolved-inputs"] check `shouldSatisfy` (not . null)

-- | A rule set whose overlay and blueprint configure the order script.
typedRules :: RuleSpec
typedRules =
    paymentRules
        { specEvidence = ["typed-datums"]
        , specBlueprints = [(orderScriptHash, "blueprints/order.cip57.json")]
        }

overlayOnly :: RuleSpec
overlayOnly =
    paymentRules
        { specEvidence = ["typed-datums"]
        , specOverlay = Just "overlay/operator.ttl"
        }

typedDatums :: Spec
typedDatums =
    describe
        "typed-datums refuses a datum at a configured script that cannot be typed"
        $ do
            forM_
                [
                    ( "a configured script with no blueprint"
                    , overlayOnly
                    , atScript 1 (inline goodOrder)
                    , "no blueprint is registered"
                    )
                ,
                    ( "a datum the blueprint does not decode"
                    , typedRules
                    , atScript 1 (inline badOrder)
                    , "does not decode the datum"
                    )
                ,
                    ( "a datum hash the transaction does not carry"
                    , typedRules
                    , atScript 1 (hashed goodOrder)
                    , "not carried"
                    )
                ,
                    ( "a datum hash another output names first"
                    , typedRules
                    , withDatumWitness goodOrder (atKeyThenScript 1 (hashed goodOrder))
                    , "another output names the same datum hash first"
                    )
                ,
                    ( "a datum holding a list"
                    , blueprintRules "blueprints/order-list.cip57.json"
                    , atScript 1 (inline listOrder)
                    , "holds a list"
                    )
                ,
                    ( "a datum that is not a constructor"
                    , blueprintRules "blueprints/bare.cip57.json"
                    , atScript 1 (inline badOrder)
                    , "not a constructor"
                    )
                ]
                $ \(label, rules, tx, why) ->
                    it ("refuses " <> label <> ", naming the transaction and the hash") $
                        withStage [paying 2 20_000_000, tx] $ \dir -> do
                            file <- writeRuleSet (dir </> "set") rules
                            sign <- signRules file dir
                            refusedToSign dir sign
                            linesWith
                                [hexOf (identityOf tx), orderScriptHash, why]
                                sign
                                `shouldSatisfy` (not . null)
                            check <- checkRules file dir
                            refusedByCheck check
                            linesWith
                                [hexOf (identityOf tx), orderScriptHash, why]
                                check
                                `shouldSatisfy` (not . null)
            forM_
                [
                    ( "an inline datum the blueprint decodes"
                    , typedRules
                    , atScript 1 (inline goodOrder)
                    )
                ,
                    ( "a datum hash carried and decoded"
                    , typedRules
                    , withDatumWitness goodOrder (atScript 1 (hashed goodOrder))
                    )
                ,
                    ( "a datum hash the script names before another output"
                    , typedRules
                    , withDatumWitness goodOrder (atScriptThenKey 1 (hashed goodOrder))
                    )
                ,
                    ( "an output at a configured script with no datum"
                    , overlayOnly
                    , atScript 1 noDatum
                    )
                ,
                    ( "an undecodable datum when the profile does not require typed-datums"
                    , typedRules{specEvidence = []}
                    , atScript 1 (inline badOrder)
                    )
                ,
                    ( "a datum at a script nobody configured"
                    , paymentRules{specEvidence = ["typed-datums"]}
                    , atScript 1 (inline badOrder)
                    )
                ]
                $ \(label, rules, tx) ->
                    it ("signs " <> label) $
                        withStage [tx] $ \dir -> do
                            file <- writeRuleSet (dir </> "set") rules
                            signRules file dir >>= signed dir 1
            it
                "names the collateral return when only it names a carried datum hash"
                $ withStage
                    [ withDatumWitness
                        goodOrder
                        (collateralReturnAt 1 (hashed goodOrder))
                    ]
                $ \dir -> do
                    file <- writeRuleSet (dir </> "set") typedRules
                    let tx = collateralReturnAt 1 (hashed goodOrder)
                        reason =
                            "datum "
                                <> datumHashHex goodOrder
                                <> " is named only by the collateral return; rules cannot see it typed"
                    sign <- signRules file dir
                    refusedToSign dir sign
                    check <- checkRules file dir
                    refusedByCheck check
                    forM_ [sign, check] $ \run -> do
                        linesWith [hexOf (identityOf tx), orderScriptHash, reason] run
                            `shouldSatisfy` (not . null)
                        runErr run `shouldSatisfy` (not . isInfixOf "another output")
            it "shows the rules the fields of a datum carried by hash"
                $ withStage
                    [withDatumWitness goodOrder (atScript 1 (hashed goodOrder))]
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") typedRules
                    writeFile
                        (dir </> "set" </> "shapes" </> "amount.shacl.ttl")
                        amountShape
                    run <- signRules rules dir
                    refusedToSign dir run
                    linesWith ["violation", "order amount 42"] run
                        `shouldSatisfy` (not . null)
            it "reports every transaction whose datum fails" $
                withStage [atScript 1 (inline badOrder), atScript 2 (inline badOrder)] $
                    \dir -> do
                        file <- writeRuleSet (dir </> "set") typedRules
                        run <- signRules file dir
                        refusedToSign dir run
                        forM_
                            [atScript 1 (inline badOrder), atScript 2 (inline badOrder)]
                            $ \tx ->
                                linesWith
                                    [hexOf (identityOf tx), "does not decode the datum"]
                                    run
                                    `shouldSatisfy` (not . null)
  where
    inline = inlineDatum
    hashed = hashedDatum
    blueprintRules file =
        typedRules{specBlueprints = [(orderScriptHash, file)]}
    amountShape =
        let field =
                "<https://lambdasistemi.github.io/cardano-rdf/fixtures/tx#Order_amount>"
        in  unlines
                [ "@prefix sh: <http://www.w3.org/ns/shacl#> ."
                , "@prefix w: <https://example.test/rules/amount#> ."
                , "w:amount a sh:NodeShape ;"
                , "  sh:targetSubjectsOf " <> field <> " ;"
                , "  sh:sparql [ sh:message \"order amount {?amount}\" ;"
                , "    sh:select \"SELECT $this ?amount WHERE { $this "
                    <> field
                    <> " ?amount . FILTER (?amount > 10) }\" ] ."
                ]

-- | A rule set made faulty by the action, and what the refusal must name.
data Fault = Fault
    { faultName :: String
    , faultSpec :: RuleSpec
    , faultBreak :: FilePath -> IO ()
    -- ^ after the rule set is written under the directory
    , faultNames :: [String]
    }

fault :: String -> (FilePath -> IO ()) -> [String] -> Fault
fault name = Fault name paymentRules

-- | Overwrite a file of the rule set.
overwrite :: FilePath -> String -> FilePath -> IO ()
overwrite file content dir = writeFile (dir </> file) content

manifest :: [(String, String)] -> String
manifest entries =
    "{" <> commas [show k <> ": " <> v | (k, v) <- entries] <> "}"
  where
    commas = foldr1 (\a b -> a <> ", " <> b)

basic :: [(String, String)]
basic = [("version", "1"), ("shapes", "\"shapes\""), ("evidence", "[]")]

faults :: [Fault]
faults =
    [ fault
        "a rule set file that is not there"
        (removeFile . (</> "rules.json"))
        ["rules.json", "cannot read", "does not exist"]
    , fault
        "a rule set file that cannot be read"
        (\dir -> setFileMode (dir </> "rules.json") 0)
        ["rules.json", "cannot read", "permission denied"]
    , fault
        "a rule set file that is not JSON"
        (overwrite "rules.json" "nonsense")
        ["rules.json", "not valid JSON"]
    , fault
        "an unknown key"
        (overwrite "rules.json" (manifest (basic <> [("shape", "\"x\"")])))
        ["rules.json", "unknown key \"shape\""]
    , fault
        "a key given twice"
        ( overwrite
            "rules.json"
            (manifest (basic <> [("evidence", "[\"resolved-inputs\"]")]))
        )
        ["rules.json", "the key \"evidence\" is given twice"]
    , fault
        "an unknown version"
        ( overwrite
            "rules.json"
            ( manifest
                [("version", "2"), ("shapes", "\"shapes\""), ("evidence", "[]")]
            )
        )
        ["rules.json", "version 2 is not supported"]
    , fault
        "an unknown evidence name"
        ( overwrite
            "rules.json"
            ( manifest
                [ ("version", "1")
                , ("shapes", "\"shapes\"")
                , ("evidence", "[\"resolved-input\"]")
                ]
            )
        )
        ["rules.json", "unknown evidence \"resolved-input\""]
    , -- the overlay is there, so only the repetition can refuse
      Fault
        "an evidence name given twice"
        overlayOnly
        ( overwrite
            "rules.json"
            ( manifest
                [ ("version", "1")
                , ("shapes", "\"shapes\"")
                , ("evidence", "[\"overlay\", \"overlay\"]")
                , ("overlay", "\"operator.ttl\"")
                ]
            )
        )
        ["rules.json", "the evidence \"overlay\" is given twice"]
    , fault
        "a missing key"
        ( overwrite
            "rules.json"
            (manifest [("version", "1"), ("evidence", "[]")])
        )
        ["rules.json", "missing key \"shapes\""]
    , fault
        "overlay evidence without an overlay file"
        ( overwrite
            "rules.json"
            ( manifest
                [ ("version", "1")
                , ("shapes", "\"shapes\"")
                , ("evidence", "[\"overlay\"]")
                ]
            )
        )
        ["rules.json", "needs an \"overlay\" file"]
    , fault
        "a shapes directory that is not there"
        ( overwrite
            "rules.json"
            ( manifest
                [("version", "1"), ("shapes", "\"nowhere\""), ("evidence", "[]")]
            )
        )
        ["nowhere", "cannot read", "does not exist"]
    , fault
        "a shapes directory with no shape file"
        (removeFile . (</> "shapes" </> "payment-minimum.shacl.ttl"))
        ["set/shapes", "no *.shacl.ttl file"]
    , fault
        "a shape file that cannot be read"
        (\dir -> createDirectory (dir </> "shapes" </> "blocked.shacl.ttl"))
        ["blocked.shacl.ttl", "cannot read"]
    , fault
        "a shape file that is not Turtle"
        (overwrite ("shapes" </> "broken.shacl.ttl") "this is not turtle")
        ["broken.shacl.ttl:1:"]
    , Fault
        "an overlay that is not there"
        overlayOnly
        (removeFile . (</> "operator.ttl"))
        ["operator.ttl", "cannot read", "does not exist"]
    , Fault
        "an unsupported construct in the overlay"
        overlayOnly
        ( overwrite
            "operator.ttl"
            "@prefix : <https://example.test/o#> .\n:a :b [ :c :d ] .\n"
        )
        ["operator.ttl", "blank-node property lists", "not supported"]
    , Fault
        "an overlay that imports another file"
        overlayOnly
        ( overwrite
            "operator.ttl"
            "@prefix owl: <http://www.w3.org/2002/07/owl#> .\n<https://example.test/o> owl:imports <other.ttl> .\n"
        )
        ["operator.ttl", "owl:imports is not followed", "other.ttl"]
    , Fault
        "a script hash in the overlay that is not hex"
        overlayOnly
        ( overwrite
            "operator.ttl"
            "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> .\n@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .\n@prefix : <https://example.test/o#> .\n:s a cardano:Entity ; rdfs:label \"s\" ; cardano:hasIdentifier _:i .\n_:i a cardano:Identifier ; cardano:leafType \"PaymentScript\" ; cardano:bytesHex \"zz\" .\n"
        )
        ["operator.ttl", "\"zz\" are not the lowercase hex"]
    , Fault
        "a governance action identifier that is not a transaction id and an index"
        overlayOnly
        (overwrite "operator.ttl" (identifierOverlay "GovActionId" "zz"))
        ["operator.ttl", "the GovActionId \"zz\" is not a transaction id"]
    , Fault
        "a governance action identifier whose index is missing"
        overlayOnly
        ( overwrite
            "operator.ttl"
            (identifierOverlay "GovActionId" (txid <> ":"))
        )
        [ "operator.ttl"
        , "the GovActionId \"" <> txid <> ":\" is not a transaction id"
        ]
    , Fault
        "a governance action identifier whose index is written with a leading zero"
        overlayOnly
        ( overwrite
            "operator.ttl"
            (identifierOverlay "GovActionId" (txid <> ":01"))
        )
        [ "operator.ttl"
        , "the GovActionId \"" <> txid <> ":01\" is not a transaction id"
        ]
    , Fault
        "a governance action identifier whose index is out of range"
        overlayOnly
        ( overwrite
            "operator.ttl"
            (identifierOverlay "GovActionId" (txid <> ":65536"))
        )
        [ "operator.ttl"
        , "the GovActionId \"" <> txid <> ":65536\" is not a transaction id"
        ]
    , Fault
        "a governance action identifier whose index is not a number"
        overlayOnly
        ( overwrite
            "operator.ttl"
            (identifierOverlay "GovActionId" (txid <> ":x"))
        )
        [ "operator.ttl"
        , "the GovActionId \"" <> txid <> ":x\" is not a transaction id"
        ]
    , Fault
        "an asset class longer than a policy and a 32 byte name"
        overlayOnly
        ( overwrite
            "operator.ttl"
            (identifierOverlay "AssetClass" (replicate 122 'a'))
        )
        [ "operator.ttl"
        , "the AssetClass \""
            <> replicate 122 'a'
            <> "\" is not a policy id and an asset name"
        ]
    , Fault
        "a blueprint that is not there"
        typedRules
        (removeFile . (</> "order.cip57.json"))
        ["order.cip57.json", "cannot read", "does not exist"]
    , Fault
        "a blueprint that is not CIP-57 JSON"
        typedRules
        (overwrite "order.cip57.json" "{}")
        ["order.cip57.json", "not a CIP-57 blueprint"]
    , Fault
        "a blueprint script that is not a script hash"
        typedRules{specBlueprints = [("zz", "blueprints/order.cip57.json")]}
        (const (pure ()))
        ["rules.json", "\"zz\" is not a script hash"]
    , Fault
        "a script given two blueprints"
        typedRules
            { specBlueprints =
                replicate 2 (orderScriptHash, "blueprints/order.cip57.json")
            }
        (const (pure ()))
        ["rules.json", orderScriptHash <> " is given two blueprints"]
    , Fault
        "an unknown key in a blueprint entry"
        typedRules
        ( overwrite
            "rules.json"
            ( manifest
                ( basic
                    <> [
                           ( "blueprints"
                           , "[{\"script\": "
                                <> show orderScriptHash
                                <> ", \"file\": \"order.cip57.json\", \"title\": \"x\"}]"
                           )
                       ]
                )
            )
        )
        ["rules.json", "unknown key \"title\""]
    ]

-- | An overlay with one entity holding one identifier.
identifierOverlay :: String -> String -> String
identifierOverlay leaf bytes = identifiersOverlay [(leaf, bytes)]

-- | An overlay with one entity for each identifier given.
identifiersOverlay :: [(String, String)] -> String
identifiersOverlay identifiers =
    unlines $
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix : <https://example.test/o#> ."
        ]
            <> concat
                [ [ ":s"
                        <> show n
                        <> " a cardano:Entity ; rdfs:label \"s\" ; cardano:hasIdentifier _:i"
                        <> show n
                        <> " ."
                  , "_:i"
                        <> show n
                        <> " a cardano:Identifier ; cardano:leafType \""
                        <> leaf
                        <> "\" ; cardano:bytesHex \""
                        <> bytes
                        <> "\" ."
                  ]
                | (n, (leaf, bytes)) <- zip [1 :: Int ..] identifiers
                ]

-- | A transaction id: 64 lowercase hex digits.
txid :: String
txid = replicate 64 'a'

refusedRuleSets :: Spec
refusedRuleSets =
    describe
        "a rule set that cannot be used is refused, naming the file and the construct"
        $ do
            unsupportedShape
            it "loads an overlay whose identifiers are well formed" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") overlayOnly
                    appendFile (dir </> "set" </> "operator.ttl") $
                        identifiersOverlay
                            [ ("GovActionId", txid <> ":65535")
                            , ("AssetClass", replicate 120 'a')
                            ]
                    signRules rules dir >>= signed dir 3
            forM_ faults $ \f ->
                it (faultName f) $
                    withStage allKeep $ \dir -> do
                        createDirectoryIfMissing True (dir </> "set")
                        rules <- writeRuleSet (dir </> "set") (faultSpec f)
                        faultBreak f (dir </> "set")
                        sign <- signRules rules dir
                        refusedToSign dir sign
                        linesWith ("rule set refused" : faultNames f) sign
                            `shouldSatisfy` (not . null)
                        check <- checkRules rules dir
                        refusedByCheck check
                        linesWith ("rule set refused" : faultNames f) check
                            `shouldSatisfy` (not . null)

{- | The construct the refusal must name is the one the rule library names
for the same bytes.
-}
unsupportedShape :: Spec
unsupportedShape =
    it "an unsupported construct in a shape" $
        withStage allKeep $ \dir -> do
            let file = "unsupported/nested-constraint.shacl.ttl"
            construct <- unsupportedConstruct file
            construct `shouldSatisfy` (not . null)
            rules <-
                writeRuleSet (dir </> "set") noRules{specShapes = [file]}
            sign <- signRules rules dir
            refusedToSign dir sign
            check <- checkRules rules dir
            refusedByCheck check
            forM_ [sign, check] $ \run ->
                linesWith
                    [ "rule set refused"
                    , "nested-constraint.shacl.ttl"
                    , "unsupported construct: " <> construct
                    ]
                    run
                    `shouldSatisfy` (not . null)

bounded :: Spec
bounded = describe "the work of a check is bounded and the bound is named" $ do
    it "a query nested deeper than the limit, at load" $
        withStage allKeep $ \dir -> do
            rules <- writeRuleSet (dir </> "set") noRules
            writeFile
                (dir </> "set" </> "shapes" </> "deep.shacl.ttl")
                ( crossShape
                    ( concat (replicate 80 "{ ")
                        <> "$this <urn:p> ?x . "
                        <> concat (replicate 80 "} ")
                    )
                )
            run <- signRules rules dir
            refusedToSign dir run
            linesWith ["deep.shacl.ttl", exceeded NestingDepth] run
                `shouldSatisfy` (not . null)
    it "a query with more results than the limit, naming the transaction" $
        withStage [manyOutputs] $ \dir -> do
            rules <- writeRuleSet (dir </> "set") noRules
            writeFile
                (dir </> "set" </> "shapes" </> "wide.shacl.ttl")
                ( crossShape
                    ( concat
                        [ "$this <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#hasOutput> ?o"
                            <> show n
                            <> " . "
                        | n <- [1 :: Int .. 6]
                        ]
                    )
                )
            run <- signRules rules dir
            refusedToSign dir run
            linesWith [hexOf (identityOf manyOutputs), exceeded Results] run
                `shouldSatisfy` (not . null)
  where
    exceeded bound = "limit exceeded: " <> T.unpack (boundName bound)
    -- ten outputs: ten to the sixth ways is over the results limit
    manyOutputs = payingOutputs 1 (replicate 10 20_000_000)
    crossShape body =
        unlines
            [ "@prefix sh: <http://www.w3.org/ns/shacl#> ."
            , "@prefix w: <https://example.test/rules/wide#> ."
            , "w:wide a sh:NodeShape ;"
            , "  sh:targetSubjectsOf <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#hasOutput> ;"
            , "  sh:sparql [ sh:message \"wide\" ;"
            , "    sh:select \"\"\"SELECT $this WHERE { " <> body <> " }\"\"\" ] ."
            ]

withoutRules :: Spec
withoutRules = describe "with no rule set configured" $ do
    it "signs a bundle no rule would pass, and prints no rule line" $
        withStage lastBreaks $ \dir -> do
            run <- signWith [] dir (vaultArgs dir) []
            signed dir 3 run
            linesWith ["violation"] run `shouldBe` []
    it "checks it with the summary it always gave" $
        withStage lastBreaks $ \dir -> do
            run <- viaCwt ["bundle", "check", dir </> "bundle.json"] ""
            runExit run `shouldBe` ExitSuccess
            runOut run `shouldSatisfy` isPrefixOf "ok: transactions=3 "
            runErr run `shouldBe` ""
    it "reads the rule set for sign and bundle check only" $
        withStage allKeep $ \dir -> do
            secret <- passphraseFile dir secretText
            run <-
                cwtWith
                    [("CWT_RULES", dir </> "no-such-rules.json")]
                    secret
                    [ "address"
                    , "--signing-key-vault"
                    , dir </> "fixed.age"
                    , "--passphrase-fd"
                    , "3"
                    , "--network-magic"
                    , "42"
                    ]
            runExit run `shouldBe` ExitSuccess

-- | Every key a bundle could try to carry rules in.
ruleKeys :: FilePath -> [(String, Value)]
ruleKeys rules =
    [ ("rules", toJSON rules)
    , ("shapes", toJSON ([] :: [String]))
    , ("profile", toJSON (["resolved-inputs"] :: [String]))
    , ("evidence", toJSON (["resolved-inputs"] :: [String]))
    , ("overlay", toJSON ("nowhere.ttl" :: String))
    , ("blueprints", toJSON [object ["script" .= orderScriptHash]])
    ]

-- | The bundle with those keys, at its top and in every transaction.
withRuleKeys :: FilePath -> BS.ByteString -> BS.ByteString
withRuleKeys rules = tamperJson (addKeys . inside)
  where
    addKeys o =
        foldr
            (\(k, v) -> KeyMap.insert (Key.fromString k) v)
            o
            (ruleKeys rules)
    inside o =
        case KeyMap.lookup "transactions" o of
            Just (Array txs) ->
                KeyMap.insert "transactions" (Array (fmap each txs)) o
            _ -> o
    each = \case
        Object t -> Object (addKeys t)
        other -> other

bundleKeys :: Spec
bundleKeys = describe "a bundle cannot supply or change rules or profile" $ do
    forM_
        [ ("a bundle that keeps the rules", allKeep, True)
        , ("a bundle that breaks them", lastBreaks, True)
        , ("a bundle with no rule set", allKeep, False)
        ]
        $ \(label, txs, configured) ->
            it ("ignores rule-like keys in " <> label) $
                withStage txs $ \dir -> do
                    permissive <-
                        writeRuleSet
                            (dir </> "permissive")
                            noRules{specShapes = ["notices/notices.shacl.ttl"]}
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    let environment = [("CWT_RULES", rules) | configured]
                        outcome = do
                            sign <- signWith environment dir (vaultArgs dir) []
                            check <-
                                viaCwtEnv environment ["bundle", "check", dir </> "bundle.json"]
                            files <- witnesses dir
                            contents <- forM (sort files) (BS.readFile . (dir </>))
                            mapM_ (removeFile . (dir </>)) files
                            pure (sign, check, contents)
                    plain <- outcome
                    raw <- BS.readFile (dir </> "bundle.json")
                    BS.writeFile (dir </> "bundle.json") (withRuleKeys permissive raw)
                    tampered <- outcome
                    tampered `shouldBe` plain

mounted :: Spec
mounted = describe "the mounted tree is the standalone program" $ do
    forM_
        [ ("refuses a violating bundle", lastBreaks)
        , ("signs a bundle that keeps the rules", allKeep)
        ]
        $ \(label, txs) ->
            forM_ [("--rules", True), ("CWT_RULES", False)] $ \(how, byFlag) ->
                it (label <> " the same, the rule set from " <> how) $
                    withStage txs $ \dir -> do
                        rules <- writeRuleSet (dir </> "set") paymentRules
                        secret <- passphraseFile dir secretText
                        let environment = [("CWT_RULES", rules) | not byFlag]
                            args =
                                ["sign", dir </> "bundle.json"]
                                    <> vaultArgs dir
                                    <> ["--rules" | byFlag]
                                    <> [rules | byFlag]
                            run program prefix = do
                                result <-
                                    invokeFull program environment secret (prefix <> args) ""
                                files <- witnesses dir
                                mapM_ (removeFile . (dir </>)) files
                                pure (result, sort files)
                        (cwt, cwtFiles) <- run Cwt []
                        (host, hostFiles) <- run Host ["wallet"]
                        runExit host `shouldBe` runExit cwt
                        runOut host `shouldBe` runOut cwt
                        asCwt (runErr host) `shouldBe` runErr cwt
                        hostFiles `shouldBe` cwtFiles
                        runExit cwt
                            `shouldBe` if txs == lastBreaks then ExitFailure 25 else ExitSuccess
    it "reads the rule set from the host's own variable first" $ do
        let mount = defaultWalletMount{mountEnvOverride = Just "HOST_"}
            environment =
                [("HOST_RULES", "host.rules.json"), ("CWT_RULES", "cwt.rules.json")]
        forM_
            [ ["sign", "b.json", "--signing-key", "k.skey"]
            , ["bundle", "check", "b.json"]
            ]
            $ \args -> do
                parsed <- parseWalletOn mount environment args
                case parsed of
                    Right command -> do
                        show command `shouldSatisfy` isInfixOf "host.rules.json"
                        show command `shouldSatisfy` (not . isInfixOf "cwt.rules.json")
                    Left why -> expectationFailure (show why)

settingSources :: Spec
settingSources = describe "where the rule set is named" $ do
    it "the configuration file key rules" $
        withStage lastBreaks $ \dir -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            writeFile (dir </> "config.yaml") ("rules: " <> rules <> "\n")
            run <-
                signWith
                    [("CWT_CONFIG_FILE", dir </> "config.yaml")]
                    dir
                    (vaultArgs dir)
                    []
            refusedToSign dir run
            linesWith ["violation"] run `shouldSatisfy` (not . null)
    it "--rules wins over CWT_RULES" $
        withStage lastBreaks $ \dir -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            run <-
                signWith
                    [("CWT_RULES", dir </> "no-such-rules.json")]
                    dir
                    (vaultArgs dir)
                    ["--rules", rules]
            refusedToSign dir run
            linesWith ["violation"] run `shouldSatisfy` (not . null)

assetFlow :: Spec
assetFlow = describe "the signer's view shows the asset flow" $ do
    it "in place of the builder's claims, one block per transaction" $
        withStage allKeep $ \dir -> do
            run <- signWith [] dir (vaultArgs dir) []
            signed dir 3 run
            forM_ allKeep $ \tx -> do
                let block = viewOf tx run
                    expected = assetFlowRows tx
                expected `shouldSatisfy` (not . null)
                forM_ expected $ \row -> block `shouldContain` ["  " <> row]
            runErr run `shouldSatisfy` (not . isInfixOf "builder claims")
            runErr run `shouldSatisfy` (not . isInfixOf "claims to move")
    it "before the passphrase is asked for, with the rules passing" $
        withStage allKeep $ \dir -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            run <-
                signWith
                    [("CWT_RULES", rules)]
                    dir
                    [ "--signing-key-vault"
                    , dir </> "fixed.age"
                    , "--passphrase-fd"
                    , "900"
                    ]
                    []
            refusedToSign dir run
            forM_ (concatMap assetFlowRows (take 1 allKeep)) $ \row ->
                lines (runErr run) `shouldContain` ["  " <> row]
    it "names the overlay's entity on the outputs it declares" $
        withStage [atScript 1 noDatum] $ \dir -> do
            rules <- writeRuleSet (dir </> "set") overlayOnly
            run <- signRules rules dir
            signed dir 1 run
            linesWith ["output", "(order script)"] run
                `shouldSatisfy` (not . null)
    it
        "says in one line that it cannot be shown, and signs, with no rule set"
        $ withStage [byronOutput 1]
        $ \dir -> do
            run <- signWith [] dir (vaultArgs dir) []
            signed dir 1 run
            linesWith ["asset flow", "cannot be shown"] run
                `shouldSatisfy` ((== 1) . length)
    it
        "and refuses when a rule set is configured and no graph can be made"
        $ withStage [byronOutput 1]
        $ \dir -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            run <- signRules rules dir
            refusedToSign dir run
            linesWith [hexOf (identityOf (byronOutput 1)), "Byron"] run
                `shouldSatisfy` (not . null)

-- | The rule set of the documentation is one the program reads.
documented :: Spec
documented = describe "docs/bundle.md" $ do
    it "has a Rules section whose example rule set cwt accepts" $
        withStage [paying 1 20_000_000] $ \dir -> do
            page <- lines <$> readFile "docs/bundle.md"
            let section = dropWhile (/= "## Rules") page
                documentedSet =
                    takeWhile (/= "```") (drop 1 (dropWhile (/= "```json") section))
            documentedSet `shouldSatisfy` (not . null)
            _ <-
                writeRuleSet
                    (dir </> "set")
                    typedRules{specOverlay = Just "overlay/operator.ttl"}
            writeFile
                (dir </> "set" </> "documented.json")
                (unlines documentedSet)
            run <- checkRules (dir </> "set" </> "documented.json") dir
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
    forM_
        ["resolved-inputs", "overlay", "typed-datums", "--rules", "CWT_RULES"]
        $ \name ->
            it ("names " <> name) $ do
                page <- readFile "docs/bundle.md"
                page `shouldSatisfy` isInfixOf name
