{- |
Module      : Cardano.Wallet.Tools.Wallet.ResolutionSpec
Description : A bundle v2 resolves every reference or is refused by name
License     : Apache-2.0

The programs are run as processes on bundles this module writes as JSON,
not through the codec under test. The transactions are built with the
ledger; the identities are the ledger's ids or an independent hash of the
bytes; the check names come from one list, in the order of the
specification's table. Every path here runs offline.
-}
module Cardano.Wallet.Tools.Wallet.ResolutionSpec (spec) where

import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (eraProtVerHigh)
import Cardano.Wallet.Tools.Sign (DetachedWitness)
import Control.Monad (forM_)
import Data.Aeson (Value)
import Data.List (isInfixOf, nub)
import Support.Chain
import Support.Ledger
import Support.Resolution
import Support.Vault (withTempDir)
import Support.Wallet (Run (..), withoutNoRulesLine)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.Resolution: a bundle v2 resolves every reference"
        $ do
            honest
            refusals
            allReported
            conflictOrder
            positions
            originalBytes
            beforeTheSigner
            submitted

-- | A producer of two outputs, and a target spending its first.
producerA, producerB, producerC :: ConwayTx
producerA = produces 1 [keyOutput 50_000_000, keyOutput 7_000_000]
producerB = produces 3 [keyOutput 9_000_000]
producerC = produces 4 [keyOutput 11_000_000]

spendingA :: ConwayTx
spendingA = targetOf (spendsOnly [outRef producerA 0]) []

hex :: ConwayTx -> String
hex = hexOf . identityOf

checked :: Value -> IO Run
checked bundle = withBundle bundle (checkStage Nothing)

accepted :: Run -> Expectation
accepted run = do
    runExit run `shouldBe` ExitSuccess
    withoutNoRulesLine (runErr run) `shouldBe` ""

refused :: Run -> Expectation
refused run = do
    runExit run `shouldBe` ExitFailure 22
    runOut run `shouldBe` ""

honest :: Spec
honest =
    describe "a bundle whose references all resolve" $ do
        it "is accepted, with the summary of a version 1 bundle" $ do
            run <- checked (bundleJson [spendingA] [honestEntry producerA])
            accepted run
            runOut run `shouldBe` "ok: transactions=1 signers=1 networkMagic=42\n"
        it "is accepted when a later target spends an earlier one's output" $ do
            let second = targetOf (spendsOnly [outRef spendingA 0]) []
            run <-
                checked (bundleJson [spendingA, second] [honestEntry producerA])
            accepted run
        it
            "does not read a version 1 bundle's references: it is accepted as before"
            $ do
                run <-
                    checked (bundleJsonV1 [targetOf (spendsOnly [unknownRef 1]) []])
                accepted run

-- | One fixture per check: what it refuses and what its line must carry.
fixtures :: [(CheckName, Value, [String])]
fixtures =
    [
        ( ProducerEnvelope
        , bundleJson
            [spendingA]
            [Entry (hex producerA) "Tx ConwayEra" "00"]
        , [hex producerA]
        )
    ,
        ( ProducerEnvelope
        , bundleJson
            [spendingA]
            [(honestEntry producerA){entryType = "TxWitness ConwayEra"}]
        , [hex producerA]
        )
    ,
        ( ProducerIdentity
        , bundleJson [spendingA] [wrongIdentity (honestEntry producerA)]
        , [hex producerA, entryIdentity (wrongIdentity (honestEntry producerA))]
        )
    ,
        ( DuplicateProducer
        , bundleJson
            [spendingA]
            [honestEntry producerA, honestEntry producerA]
        , [hex producerA]
        )
    ,
        ( ConflictingProducer
        , bundleJson
            [spendingA]
            [honestEntry producerA, honestEntry (invalidated producerA)]
        , [hex producerA]
        )
    ,
        ( ConflictingProducer
        , bundleJson
            [spendingA, secondOfA]
            [honestEntry producerA, honestEntry spendingA]
        , [hex spendingA]
        )
    ,
        ( MissingProducer
        , bundleJson [missingSpending] []
        , [hex missingSpending, refText (unknownRef 1), "spending"]
        )
    ,
        ( MissingProducer
        , bundleJson [missingCollateral] [honestEntry producerA]
        , [hex missingCollateral, refText (unknownRef 2), "collateral"]
        )
    ,
        ( MissingProducer
        , bundleJson [missingReference] [honestEntry producerA]
        , [hex missingReference, refText (unknownRef 3), "reference"]
        )
    ,
        ( ForwardDependency
        , bundleJson [forwardFirst, forwardSecond] [honestEntry producerA]
        , [hex forwardFirst, refText (outRef forwardSecond 0)]
        )
    ,
        ( OutputIndex
        , bundleJson [pastTheEnd] [honestEntry producerA]
        , [hex pastTheEnd, refText (outRef producerA 5)]
        )
    ,
        ( CollateralReturn
        , bundleJson [intoTheReturn] [honestEntry producerR]
        , [hex intoTheReturn, refText (outRef producerR 1)]
        )
    ,
        ( ExtraneousProducer
        , bundleJson
            [spendingA]
            [honestEntry producerA, honestEntry producerB]
        , [hex producerB]
        )
    ]

secondOfA :: ConwayTx
secondOfA = targetOf (spendsOnly [outRef spendingA 0]) []

missingSpending
    , missingCollateral
    , missingReference
    , twoMissing
        :: ConwayTx
twoMissing = targetOf (spendsOnly [unknownRef 1, unknownRef 6]) []
missingSpending = targetOf (spendsOnly [unknownRef 1]) []
missingCollateral =
    targetOf
        (spendsOnly [outRef producerA 0]){collateralRefs = [unknownRef 2]}
        []
missingReference =
    targetOf
        (spendsOnly [outRef producerA 0]){referenceRefs = [unknownRef 3]}
        []

forwardFirst, forwardSecond :: ConwayTx
forwardSecond = targetOf (spendsOnly [outRef producerA 0]) []
forwardFirst = targetOf (spendsOnly [outRef forwardSecond 0]) []

pastTheEnd :: ConwayTx
pastTheEnd = targetOf (spendsOnly [outRef producerA 5]) []

producerR :: ConwayTx
producerR =
    producesWithReturn 2 [keyOutput 50_000_000] (keyOutput 3_000_000)

intoTheReturn :: ConwayTx
intoTheReturn = targetOf (spendsOnly [outRef producerR 1]) []

refusals :: Spec
refusals =
    describe "bundle check refuses each failure by its name" $ do
        forM_ (zip [1 :: Int ..] fixtures) $ \(n, (name, bundle, mentions)) ->
            it
                ( checkName name
                    <> " (fixture "
                    <> show n
                    <> ") is refused with that name alone"
                )
                $ do
                    run <- checked bundle
                    refused run
                    nub (namesOf (withoutNoRulesLine (runErr run)))
                        `shouldBe` [checkName name]
                    filter
                        (\line -> all (`isInfixOf` line) mentions)
                        (linesNamed name (withoutNoRulesLine (runErr run)))
                        `shouldSatisfy` (not . null)
        it "every check of the table has a fixture" $
            nub [name | (name, _, _) <- fixtures]
                `shouldBe` producerChecks

allReported :: Spec
allReported =
    describe "every failed check is reported" $
        it "in the order of the table, then the order of the bundle" $ do
            let producerD = produces 5 [keyOutput 12_000_000]
                unreferenced = produces 8 [keyOutput 1_000_000]
                third =
                    targetOf
                        (spendsOnly [outRef producerB 0, outRef producerD 0])
                        []
                first =
                    targetOf
                        ( spendsOnly
                            [ outRef producerA 0
                            , outRef producerA 9
                            , unknownRef 4
                            , outRef third 0
                            ]
                        )
                        []
                second =
                    targetOf
                        ( spendsOnly
                            [ outRef producerA 1
                            , unknownRef 5
                            , outRef producerR 1
                            ]
                        )
                        []
            run <-
                checked
                    ( bundleJson
                        [first, second, third]
                        [ wrongIdentity (honestEntry producerA)
                        , honestEntry producerB
                        , honestEntry producerB
                        , honestEntry producerD
                        , honestEntry (invalidated producerD)
                        , honestEntry producerR
                        , honestEntry producerC
                        , Entry (hex unreferenced) "Tx ConwayEra" "00"
                        ]
                    )
            refused run
            namesOf (withoutNoRulesLine (runErr run))
                `shouldBe` map
                    checkName
                    ( tableOrder
                        [ ExtraneousProducer
                        , CollateralReturn
                        , OutputIndex
                        , ForwardDependency
                        , MissingProducer
                        , MissingProducer
                        , ConflictingProducer
                        , DuplicateProducer
                        , ProducerIdentity
                        , ProducerEnvelope
                        ]
                    )
            let missing = linesNamed MissingProducer (withoutNoRulesLine (runErr run))
            map
                (\line -> (hex first `isInfixOf` line, hex second `isInfixOf` line))
                missing
                `shouldBe` [(True, False), (False, True)]

-- | Within the conflicts, the bundle order of the producers.
conflictOrder :: Spec
conflictOrder =
    describe
        "conflicting producers are reported in the order they are carried"
        $ it
            "a producer that is also a target comes before the pair that differ"
        $ do
            run <-
                checked
                    ( bundleJson
                        [spendingA]
                        [ honestEntry spendingA
                        , honestEntry producerB
                        , honestEntry (invalidated producerB)
                        , honestEntry producerA
                        ]
                    )
            refused run
            map (takeWhile (/= ':')) (lines (withoutNoRulesLine (runErr run)))
                `shouldBe` replicate 2 (checkName ConflictingProducer)
            case linesNamed ConflictingProducer (withoutNoRulesLine (runErr run)) of
                [first, second] -> do
                    first `shouldSatisfy` isInfixOf (hex spendingA)
                    second `shouldSatisfy` isInfixOf (hex producerB)
                found ->
                    expectationFailure
                        ("two lines expected, found " <> show found)

positions :: Spec
positions =
    describe "a missing producer names the position of the reference"
        $ forM_
            [
                ( "spending"
                , missingSpending
                , [honestEntry producerA]
                , ["collateral", "reference"]
                )
            ,
                ( "collateral"
                , missingCollateral
                , [honestEntry producerA]
                , ["spending input", "reference input"]
                )
            ,
                ( "reference"
                , missingReference
                , [honestEntry producerA]
                , ["spending input", "collateral input"]
                )
            ]
        $ \(position, tx, entries, others) ->
            it position $ do
                run <- checked (bundleJson [tx] entries)
                refused run
                case linesNamed MissingProducer (withoutNoRulesLine (runErr run)) of
                    [line] -> do
                        line `shouldSatisfy` isInfixOf (position <> " input")
                        forM_ others $ \other ->
                            line `shouldSatisfy` (not . isInfixOf other)
                    found ->
                        expectationFailure
                            ("one missing-producer line expected, found " <> show found)

originalBytes :: Spec
originalBytes =
    describe "identity is the hash of the body bytes as they are carried" $ do
        let producer = produces 6 [keyOutput 40_000_000, keyOutput 1_000_000]
            plain = nonCanonical producer
            canonical = serialize' (eraProtVerHigh @ConwayEra) producer
            spending = targetOf (spendsOnly [nonCanonicalRef plain 0]) []
        it
            "the fixture is a transaction the ledger reads under another identity"
            $ do
                nonCanonicalBytes plain `shouldSatisfy` (/= canonical)
                nonCanonicalHash plain `shouldSatisfy` (/= identityOf producer)
                identityOf (txFromCbor (nonCanonicalBytes plain))
                    `shouldBe` nonCanonicalHash plain
        it
            "a producer encoded non-canonically, recorded under the hash of those bytes, is accepted"
            $ do
                run <-
                    checked
                        ( bundleJson
                            [spending]
                            [entryRecording (nonCanonicalHash plain) (nonCanonicalBytes plain)]
                        )
                accepted run
        it
            "the same body encoded canonically, recorded under that identity, is refused"
            $ do
                run <-
                    checked
                        ( bundleJson
                            [spending]
                            [entryRecording (nonCanonicalHash plain) canonical]
                        )
                refused run
                linesNamed ProducerIdentity (withoutNoRulesLine (runErr run))
                    `shouldSatisfy` (not . null)

beforeTheSigner :: Spec
beforeTheSigner =
    describe "sign refuses before the signer is resolved or opened" $
        it "by the same names, with no witness and no passphrase read" $
            withBundle (bundleJson [twoMissing] []) $ \stage -> do
                let opening = "cannot read the passphrase from descriptor 900"
                    signer =
                        [ "--signing-key-vault"
                        , stageDir stage </> "fixed.age"
                        , "--passphrase-fd"
                        , "900"
                        ]
                run <- signStage Nothing signer stage
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                everyMissing twoMissing (runErr run)
                runErr run
                    `shouldSatisfy` (not . isInfixOf opening)
                signedWitnesses stage `shouldReturn` []
                -- the control: the same signer is read when nothing refuses
                withBundle (bundleJson [spendingA] [honestEntry producerA]) $ \good -> do
                    control <-
                        signStage
                            Nothing
                            [ "--signing-key-vault"
                            , stageDir good </> "fixed.age"
                            , "--passphrase-fd"
                            , "900"
                            ]
                            good
                    runErr control `shouldSatisfy` isInfixOf opening

submitted :: Spec
submitted =
    describe
        "submit refuses what check refuses and sends the targets alone"
        $ do
            it "a missing producer is refused before anything is sent" $
                submitting (bundleJson [twoMissing] []) [] $ \fake (code, err) -> do
                    code `shouldBe` ExitFailure 10
                    everyMissing twoMissing err
                    sentIds fake `shouldReturn` []
            it "the producers are carried and never sent"
                $ submitting
                    (bundleJson [spendingA] [honestEntry producerA])
                    [witnessFor fixedKey spendingA]
                $ \fake (code, err) -> do
                    (code, err) `shouldBe` (ExitSuccess, err)
                    sentIds fake `shouldReturn` [identityOf spendingA]
            it
                "a transaction already on the chain is skipped and the next one is sent"
                $ submittingOn
                    ( \c ->
                        c
                            { fsHeld = [identityOf spendingA]
                            , fsOutputs = [(outRef spendingA 0, keyOutput 20_000_000)]
                            }
                    )
                    (bundleJson [spendingA, secondOfA] [honestEntry producerA])
                    [witnessFor fixedKey secondOfA]
                $ \fake (code, err) -> do
                    (code, err) `shouldBe` (ExitSuccess, err)
                    sentIds fake `shouldReturn` [identityOf secondOfA]

-- | Submit the bundle with the witnesses on a chain that holds what A produced.
submitting
    :: Value
    -> [(FilePath, DetachedWitness)]
    -> (Fake -> (ExitCode, String) -> IO a)
    -> IO a
submitting = submittingOn id

-- | The same on the chain the function makes of the usual one.
submittingOn
    :: (FakeSetup -> FakeSetup)
    -> Value
    -> [(FilePath, DetachedWitness)]
    -> (Fake -> (ExitCode, String) -> IO a)
    -> IO a
submittingOn onChain bundle witnesses check = withTempDir "v2-submit" $ \dir -> do
    let file = dir </> "bundle.json"
        witnessDir = dir </> "witnesses"
    writeValue file bundle
    createDirectoryIfMissing True witnessDir
    writeWitnessFiles witnessDir witnesses
    fake <-
        newFake
            ( onChain
                setup
                    { fsOutputs = [(outRef producerA 0, keyOutput 50_000_000)]
                    , fsPlans = [Accept 0]
                    }
            )
    (code, _, err) <-
        runSubmitArgs
            fake
            [ "submit"
            , file
            , "--witnesses"
            , witnessDir
            , "--koios-url"
            , koiosUrl
            , "--network-magic"
            , "42"
            ]
    check fake (code, err)

{- | The output names every failed reference of the target: one
missing-producer refusal per reference, each with the target and its
reference, and nothing else.
-}
everyMissing :: ConwayTx -> String -> Expectation
everyMissing target err = do
    map (takeWhile (/= ':')) (refusalsOf err)
        `shouldBe` replicate 2 (checkName MissingProducer)
    forM_ (refusalsOf err) $ \line ->
        line `shouldSatisfy` isInfixOf (hex target)
    forM_ [unknownRef 1, unknownRef 6] $ \ref ->
        length (filter (isInfixOf (refText ref)) (refusalsOf err))
            `shouldBe` 1
