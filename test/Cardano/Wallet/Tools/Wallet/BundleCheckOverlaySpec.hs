{- |
Module      : Cardano.Wallet.Tools.Wallet.BundleCheckOverlaySpec
Description : bundle check takes the signer's own overlay, as sign does
License     : Apache-2.0

One rule set package serves every signer of an application and names no
payer; the signer's own overlay names the payer. Each requirement of the
change is a group: the overlay is joined before the rules run, its line is
printed, an overlay that redefines or is malformed is refused before the
bundle is read, the payment keys it declares are shown and not opened, the
package of the cardano-keri repository that names no payer passes with the
signer's overlay, and without the option nothing moves. The program is run
as a process. Every refusal @sign@ gives is obtained from @sign@ run on the
same overlay; the key hash, the address, the digest and the transactions
come from the ledger, a bech32 encoder and a hash library, never from the
code under test.
-}
module Cardano.Wallet.Tools.Wallet.BundleCheckOverlaySpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isSpace)
import Data.List (isInfixOf, isPrefixOf, tails)
import Data.Text qualified as T
import Support.Ledger
import Support.LocalOverlay
import Support.Offline
import Support.Resolution
    ( Stage (..)
    , bundleJson
    , hexBytes
    , honestEntry
    , withBundle
    )
import Support.RuleRuns
import Support.Rules
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.BundleCheckOverlay: bundle check takes the signer's own overlay"
        $ do
            overlayJoined
            overlayLine
            addOnlyAndMalformed
            declaredKeysShown
            issueReproduction
            restUnchanged

-- | The overlay of the fixed key, as a signer writes it.
honest :: String
honest =
    payerOverlay
        (keyHashBytes fixedKey)
        (addressText (addressOf fixedKey))

-- | The overlay of a payer that is not the fixed key.
ofStranger :: String
ofStranger =
    payerOverlay
        (keyHashBytes strangerKey)
        (addressText (addressOf strangerKey))

-- | A transaction that pays the payer and the application script.
paysPayer :: ConwayTx
paysPayer = atKeyThenScript 1 noDatum

-- | The lines of a run's standard error.
errLines :: Run -> [String]
errLines = lines . runErr

{- | @bundle check@ of the stage's bundle under the package, with the
arguments given after it and nothing else in the environment.
-}
checkWith :: FilePath -> FilePath -> [String] -> IO Run
checkWith dir rules extra =
    viaCwtEnv
        []
        ( ["bundle", "check", dir </> "bundle.json", "--rules", rules] <> extra
        )

-- | @bundle check@ of a bundle file that is not there.
checkAbsent :: FilePath -> FilePath -> [String] -> IO Run
checkAbsent dir rules extra =
    viaCwtEnv
        []
        ( ["bundle", "check", dir </> "absent.json", "--rules", rules] <> extra
        )

-- | The refusal of the overlay in a run, from its first word to the end of its line.
overlayRefusal :: Run -> [String]
overlayRefusal run =
    [ r
    | line <- errLines run
    , r <-
        take 1 [t | t <- tails line, "local overlay refused: " `isPrefixOf` t]
    ]

-- | The line that names the overlay: its path and the digest of its bytes.
overlayLineOf :: FilePath -> IO String
overlayLineOf path = do
    digest <- sha256Hex <$> BS.readFile path
    pure ("local overlay: " <> path <> " sha256:" <> digest)

-- | What a run says on standard error after its @rule set:@ line.
afterRuleSet :: Run -> [String]
afterRuleSet run =
    case dropWhile (not . ("rule set: " `isPrefixOf`)) (errLines run) of
        _ : next -> next
        [] -> []

-- | The words of the rules refusing an output at a stranger.
neitherPayer :: String
neitherPayer = "neither the payer nor the application script"

-- * overlay-joined

overlayJoined :: Spec
overlayJoined =
    describe
        "overlay-joined: the rules see the payer the signer's overlay declares"
        $ do
            it "refuses the honest bundle without the overlay and passes it with" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    without <- checkWith dir rules []
                    refused without
                    runErr without `shouldSatisfy` isInfixOf neitherPayer
                    with <- checkWith dir rules (localArg local)
                    passes with
                    lines (runOut with) `shouldSatisfy` all ("ok: " `isPrefixOf`)
            it "the verdict is the verdict of sign on the same overlay" $
                forM_ [(honest, ExitSuccess), (ofStranger, ExitFailure 25)] $
                    \(text, signStatus) ->
                        withStage [paysPayer] $ \dir -> do
                            rules <- applicationPackage dir
                            local <- writeLocal dir "local.ttl" text
                            checked <- checkWith dir rules (localArg local)
                            signRun <- signedWith dir rules (localArg local)
                            runExit signRun `shouldBe` signStatus
                            (runExit checked == ExitSuccess)
                                `shouldBe` (runExit signRun == ExitSuccess)
            it
                "an overlay whose payer is another key does not make the output pass"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" ofStranger
                    run <- checkWith dir rules (localArg local)
                    refused run
                    runErr run `shouldSatisfy` isInfixOf neitherPayer
            it "the variable names the file too" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    run <-
                        viaCwtEnv
                            [("CWT_RULES", rules), ("CWT_LOCAL_OVERLAY", local)]
                            ["bundle", "check", dir </> "bundle.json"]
                    passes run
            it "the key of the configuration file names the file too" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    let config = dir </> "config.yaml"
                    BSL.writeFile config . encode . object $
                        [ Key.fromString "rules" .= rules
                        , Key.fromString "local-overlay" .= local
                        ]
                    run <-
                        viaCwtEnv
                            []
                            ["--wallet-config", config, "bundle", "check", dir </> "bundle.json"]
                    passes run
            it
                "the option with no rule set package is a usage error with the line sign gives, before anything is read"
                $ withStage [paysPayer]
                $ \dir -> do
                    local <- writeLocal dir "local.ttl" honest
                    secret <- passphraseFile dir secretText
                    signRun <-
                        cwtWith
                            []
                            secret
                            ( ["sign", dir </> "bundle.json"]
                                <> vaultArgs dir
                                <> localArg local
                            )
                    runExit signRun `shouldBe` ExitFailure 1
                    let signLines =
                            filter (isInfixOf "no rule set package") (errLines signRun)
                    length signLines `shouldBe` 1
                    -- the bundle is not even there: nothing is read first
                    run <-
                        viaCwtEnv
                            []
                            (["bundle", "check", dir </> "absent.json"] <> localArg local)
                    runExit run `shouldBe` ExitFailure 1
                    runOut run `shouldBe` ""
                    errLines run `shouldSatisfy` (\ls -> all (`elem` ls) signLines)
                    runErr run `shouldNotSatisfy` isInfixOf "cannot read"
            it
                "an overlay file that is not there, with no rule set package, gives the same usage error and not a read refusal"
                $ withStage [paysPayer]
                $ \dir -> do
                    let missing = dir </> "missing.ttl"
                    secret <- passphraseFile dir secretText
                    signRun <-
                        cwtWith
                            []
                            secret
                            ( ["sign", dir </> "bundle.json"]
                                <> vaultArgs dir
                                <> localArg missing
                            )
                    runExit signRun `shouldBe` ExitFailure 1
                    let signLines =
                            filter (isInfixOf "no rule set package") (errLines signRun)
                    length signLines `shouldBe` 1
                    run <-
                        viaCwtEnv
                            []
                            (["bundle", "check", dir </> "bundle.json"] <> localArg missing)
                    runExit run `shouldBe` ExitFailure 1
                    runOut run `shouldBe` ""
                    errLines run `shouldSatisfy` (\ls -> all (`elem` ls) signLines)
                    runErr run `shouldNotSatisfy` isInfixOf "cannot read"

-- * overlay-line

overlayLine :: Spec
overlayLine =
    describe
        "overlay-line: the line that names the overlay comes after the rule set line, whatever the outcome"
        $ do
            it "is printed when the bundle passes" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    expected <- overlayLineOf local
                    run <- checkWith dir rules (localArg local)
                    passes run
                    take 2 (afterRuleSet run)
                        `shouldBe` ["context: none in use", expected]
            it "is printed when the rules refuse the bundle" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" ofStranger
                    expected <- overlayLineOf local
                    run <- checkWith dir rules (localArg local)
                    refused run
                    take 2 (afterRuleSet run)
                        `shouldBe` ["context: none in use", expected]
            it "is printed when the bundle cannot be read" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    expected <- overlayLineOf local
                    run <- checkAbsent dir rules (localArg local)
                    refused run
                    runErr run `shouldSatisfy` isInfixOf "cannot read"
                    take 2 (afterRuleSet run)
                        `shouldBe` ["context: none in use", expected]
            it "is printed once, and not without the option" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    with <- checkWith dir rules (localArg local)
                    expected <- overlayLineOf local
                    length (filter (== expected) (errLines with))
                        `shouldBe` 1
                    without <- checkWith dir rules []
                    runErr without `shouldNotSatisfy` isInfixOf "local overlay"

-- * add-only-and-malformed

addOnlyAndMalformed :: Spec
addOnlyAndMalformed =
    describe
        "add-only-and-malformed: the overlay is refused before the bundle is read, as sign refuses it"
        $ do
            forM_ refusedOverlays $ \(why, text) ->
                it
                    ( "refuses "
                        <> why
                        <> " with the line of sign, status 22, before the bundle is read"
                    )
                    $ withStage [paysPayer]
                    $ \dir -> do
                        rules <- applicationPackage dir
                        local <- writeLocal dir "local.ttl" text
                        signRun <- signedWith dir rules (localArg local)
                        runExit signRun `shouldBe` ExitFailure 25
                        let wanted = overlayRefusal signRun
                        length wanted `shouldBe` 1
                        -- whole lines: sign prefixes its refusals with the program, bundle
                        -- check prints its failures bare; the refusal text is the same
                        forM_ wanted $ \line ->
                            errLines signRun `shouldSatisfy` elem ("cwt: " <> line)
                        -- the bundle is not there: the overlay is refused first
                        absent <- checkAbsent dir rules (localArg local)
                        refused absent
                        overlayRefusal absent `shouldBe` wanted
                        forM_ wanted $ \line ->
                            errLines absent `shouldSatisfy` elem line
                        runErr absent `shouldNotSatisfy` isInfixOf "cannot read"
                        -- and with the bundle there, the same
                        there <- checkWith dir rules (localArg local)
                        refused there
                        overlayRefusal there `shouldBe` wanted
                        forM_ wanted $ \line ->
                            errLines there `shouldSatisfy` elem line
            it
                "the overlay of the key is not refused, the control of the two above"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    run <- checkWith dir rules (localArg local)
                    passes run
                    overlayRefusal run `shouldBe` []
  where
    refusedOverlays =
        [
            ( "an overlay that redefines a term of the package"
            , alsoDeclaring
                honest
                [ "<urn:ckeri:overlay#ckeri_application> rdfs:label \"signer.payer\" ."
                ]
            )
        ,
            ( "an overlay with an identifier that is not well formed"
            , overlayFor "mine" "PaymentKey" (BS.pack [1, 2, 3])
            )
        ]

-- * declared-keys-shown

declaredKeysShown :: Spec
declaredKeysShown =
    describe
        "declared-keys-shown: the payment keys the overlay declares are shown, and no key is opened"
        $ do
            it
                "shows the key of the overlay with its labels, after the overlay line"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    expected <- overlayLineOf local
                    run <- checkWith dir rules (localArg local)
                    passes run
                    let labels =
                            -- sorted: the address text sorts before the role
                            T.unpack (addressText (addressOf fixedKey))
                                <> ", signer.payer"
                        line =
                            "local overlay: the payment key "
                                <> hexOf (keyHashBytes fixedKey)
                                <> " ("
                                <> labels
                                <> ") is checked when signing"
                    filter ("local overlay: the payment key" `isPrefixOf`) (errLines run)
                        `shouldBe` [line]
                    drop 2 (afterRuleSet run) `shouldSatisfy` elem line
                    take 2 (afterRuleSet run)
                        `shouldBe` ["context: none in use", expected]
            it
                "shows one line for each key, and does not refuse a key that is not the signer's, where sign does"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    let second = BS.replicate 28 9
                    local <-
                        writeLocal dir "local.ttl" $
                            alsoDeclaring
                                honest
                                [ ":second a cardano:Entity ;"
                                , "  rdfs:label \"second.payer\" ;"
                                , "  cardano:hasIdentifier _:second ."
                                , "_:second a cardano:Identifier ;"
                                , "  cardano:leafType \"PaymentKey\" ;"
                                , "  cardano:bytesHex \"" <> BC.unpack (B16.encode second) <> "\" ."
                                ]
                    run <- checkWith dir rules (localArg local)
                    passes run
                    let shownKeys =
                            filter
                                ("local overlay: the payment key" `isPrefixOf`)
                                (errLines run)
                    -- each key has its own line, once, and no other line is a key line
                    shownKeys
                        `shouldMatchList` [ "local overlay: the payment key "
                                                <> hexOf (keyHashBytes fixedKey)
                                                <> " ("
                                                <> T.unpack (addressText (addressOf fixedKey))
                                                <> ", signer.payer) is checked when signing"
                                          , "local overlay: the payment key "
                                                <> hexOf second
                                                <> " (second.payer) is checked when signing"
                                          ]
                    signRun <- signedWith dir rules (localArg local)
                    runExit signRun `shouldBe` ExitFailure 25
                    runErr signRun `shouldSatisfy` isInfixOf payerRefusal
                    runErr run `shouldNotSatisfy` isInfixOf payerRefusal
            it "shows no key line for an overlay that declares no payment key" $
                withStage [atScript 1 noDatum] $ \dir -> do
                    rules <- applicationPackage dir
                    local <-
                        writeLocal dir "local.ttl" $
                            overlayFor "mine.script" "PaymentScript" (BS.replicate 28 5)
                    run <- checkWith dir rules (localArg local)
                    passes run
                    runErr run `shouldNotSatisfy` isInfixOf "is checked when signing"
            it
                "opens no key: no key and no passphrase is given, and none is asked for"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    run <- checkWith dir rules (localArg local)
                    passes run
                    runErr run `shouldNotSatisfy` isInfixOf "signing with"

-- * issue-reproduction

-- | The package of cardano-keri that names no payer, as that repository committed it.
keriPackage :: FilePath
keriPackage = "test/fixtures/rules/cardano-keri/other-steps"

-- | The overlay of that package's own payer, as it commits it.
keriPayer :: FilePath
keriPayer = keriPackage </> "examples" </> "payer.local-overlay.ttl"

-- | The words of the report of an output at a stranger.
strangerOutput :: String
strangerOutput =
    "an output is placed at a credential that is neither the payer nor a script of the deployment"

-- | A transaction of a file of hex, by the ledger's decoder.
txOfHexFile :: FilePath -> IO ConwayTx
txOfHexFile path =
    txFromCbor . hexBytes . filter (not . isSpace) <$> readFile path

{- | The bundle of version 2 of an example of @nothing-but-payments@, with
the producer of the package.
-}
withExample :: FilePath -> (FilePath -> IO a) -> IO a
withExample name action = do
    tx <-
        txOfHexFile
            (keriPackage </> "examples" </> "nothing-but-payments" </> name)
    producer <-
        txOfHexFile (keriPackage </> "examples" </> "producer.hex")
    withBundle
        (bundleJson [tx] [honestEntry producer])
        (action . stageDir)

issueReproduction :: Spec
issueReproduction =
    describe
        "issue-reproduction: the package of cardano-keri that names no payer passes with the signer's overlay"
        $ do
            it
                "the fixture is the package, its commit is recorded, and its rule says what the tests look for"
                $ do
                    rule <-
                        readFile
                            (keriPackage </> "rules" </> "nothing-but-payments.shacl.ttl")
                    rule `shouldSatisfy` isInfixOf strangerOutput
                    recorded <- readFile "test/fixtures/rules/cardano-keri/PROVENANCE.md"
                    recorded
                        `shouldSatisfy` isInfixOf "02dd5083d64b8cd843b024648d904ceeef6087d6"
            it
                "the honest bundle is refused without the overlay, with the line of the stranger"
                $ withExample "honest.hex"
                $ \dir -> do
                    run <- checkWith dir keriPackage []
                    refused run
                    runErr run `shouldSatisfy` isInfixOf strangerOutput
            it "the honest bundle passes with the overlay of the payer" $
                withExample "honest.hex" $ \dir -> do
                    run <- checkWith dir keriPackage (localArg keriPayer)
                    passes run
                    runErr run `shouldNotSatisfy` isInfixOf strangerOutput
                    lines (runOut run) `shouldSatisfy` all ("ok: " `isPrefixOf`)
            it
                "the bundle of the stranger-output example is still refused with the overlay"
                $ withExample "stranger-output.hex"
                $ \dir -> do
                    run <- checkWith dir keriPackage (localArg keriPayer)
                    refused run
                    runErr run `shouldSatisfy` isInfixOf strangerOutput

-- * rest-unchanged

-- | The cases of the committed output of @bundle check@ without the option.
goldenCases :: IO [(String, [String])]
goldenCases = do
    text <- readFile "test/fixtures/bundle-check/cases"
    pure [(name, args) | line <- lines text, name : args <- [words line]]

restUnchanged :: Spec
restUnchanged =
    describe
        "rest-unchanged: without the option bundle check says what it said"
        $ do
            cases <- runIO goldenCases
            it "has the cases of the goldens, of every outcome" $
                map fst cases
                    `shouldBe` ["pass-no-rules", "pass-rules", "rules-refuse", "unreadable"]
            forM_ cases $ \(name, args) ->
                it
                    ( "gives the output and the status of the commit before the option: "
                        <> name
                    )
                    $ do
                        let path ext = "test/fixtures/bundle-check/" <> name <> ext
                        out <- readFile (path ".out")
                        err <- readFile (path ".err")
                        status <- readFile (path ".status")
                        run <- viaCwt args ""
                        -- the bytes, the final newline of each stream included
                        (runOut run, runErr run, runExit run)
                            `shouldBe` (out, err, statusOf status)
            it
                "the rule set line is the package's own with and without the option"
                $ withStage [paysPayer]
                $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    without <- checkWith dir rules []
                    with <- checkWith dir rules (localArg local)
                    take 1 (errLines with) `shouldBe` take 1 (errLines without)
                    take 1 (errLines without)
                        `shouldSatisfy` all ("rule set: " `isPrefixOf`)
                    runErr without `shouldNotSatisfy` isInfixOf "is checked when signing"

-- | A run that succeeded; a failure says what the run printed.
passes :: Run -> Expectation
passes run =
    (runExit run == ExitSuccess)
        `orFail` ("exit " <> show (runExit run) <> ", standard error: " <> runErr run)

-- | A refusal of @bundle check@: status 22 and nothing on standard output.
refused :: Run -> Expectation
refused run =
    (runExit run == ExitFailure 22 && null (runOut run))
        `orFail` ( "exit "
                    <> show (runExit run)
                    <> ", standard output: "
                    <> runOut run
                    <> ", standard error: "
                    <> runErr run
                 )

orFail :: Bool -> String -> Expectation
orFail ok message = if ok then pure () else expectationFailure message

-- | The exit status a committed @.status@ file records.
statusOf :: String -> ExitCode
statusOf text = case read text :: Int of
    0 -> ExitSuccess
    n -> ExitFailure n
