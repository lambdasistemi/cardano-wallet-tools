{- |
Module      : Cardano.Wallet.Tools.Wallet.EvidenceSpec
Description : A bundle v2 carries the evidence the signer's rules need
License     : Apache-2.0

The programs are run as processes on bundles written as JSON by
"Support.Resolution", a vault of the fixed key and a rule set written for
the run. The rule set of the self-swap is the upstream shape and the
Sundae order blueprint, copied byte for byte; the treasury and the order
script are read from those files, the message of the rule from the shape
file, the identities from the ledger and the asset-flow rows from the
graph library's own renderer. Every path here runs offline.
-}
module Cardano.Wallet.Tools.Wallet.EvidenceSpec (spec) where

import Cardano.Ledger.Address (serialiseAddr)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (collateralReturnTxBodyL)
import Cardano.Ledger.Api.Tx.Out
    ( addrTxOutL
    , datumTxOutL
    , mkBasicTxOut
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Lens.Micro ((&), (.~), (^.))
import Support.Ledger
import Support.Payment (maryValue)
import Support.Resolution
import Support.Rules
    ( RuleSpec (..)
    , badOrder
    , byronAddress
    , hashedDatum
    , inlineDatum
    , messageFragments
    , noRules
    , noRulesPass
    , packagePass
    , packagePassOf
    , selfSwapRule
    , withDatumWitness
    , writeRuleSet
    )
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
    treasury <- runIO treasuryHash
    order <- runIO orderScript
    describe
        "Cardano.Wallet.Tools.Wallet.Evidence: the rules see the transactions that produced the inputs"
        $ do
            selfSwap treasury order
            positions treasury
            referencedOnly treasury
            producersAreEvidence
            typedEvidence order
            inputRows
            multiAssetRows
            byronEvidence order
            byronReferenced order
            predicateFocus
            evidenceNodes

-- | The treasury's 28 bytes, and some other script's.
elsewhere :: BS.ByteString
elsewhere = BS.replicate 28 0x44

{- | A swap order that spends the first output of the producer and pays an
order whose destination is the bytes given.
-}
swapping :: String -> ConwayTx -> BS.ByteString -> ConwayTx
swapping order producer destination =
    targetOf
        (spendsOnly [outRef producer 0])
        [orderOutput order (orderDatum destination)]

-- | A producer whose first output is at the treasury.
treasuryProducer :: String -> Int -> ConwayTx
treasuryProducer treasury n =
    produces n [treasuryOutput treasury 100_000_000, keyOutput 3_000_000]

-- | A producer whose first output is paid to a key.
keyProducer :: Int -> ConwayTx
keyProducer n = produces n [keyOutput 100_000_000, keyOutput 3_000_000]

{- | What the whole message of the rule says for a destination that is not
the treasury: its text around the placeholders, and between the last two
the destination, in that order.
-}
needlesOf :: [String] -> [String]
needlesOf fragments = init fragments <> [hexOf elsewhere] <> [last fragments]

selfSwap :: String -> String -> Spec
selfSwap treasury order =
    describe "the self-swap rule on the real input addresses" $ do
        let rules = selfSwapRules order
            producer = treasuryProducer treasury 11
            firing = swapping order producer elsewhere
            passing = swapping order producer (hexBytes treasury)
            entries = [honestEntry producer]
        it
            "fires: bundle check exits 22 with the shape's message, sign exits 25 with no witness"
            $ withBundle (bundleJson [firing] entries)
            $ \stage -> do
                set <- writeRuleSet (stageDir stage </> "set") rules
                fragments <- messageFragments selfSwapRule
                fragments `shouldSatisfy` (not . null)
                check <- checkStage (Just set) stage
                runExit check `shouldBe` ExitFailure 22
                runOut check `shouldBe` ""
                lines (runErr check)
                    `shouldSatisfy` any (inOrder (needlesOf fragments))
                sign <- signStage (Just set) (vaultArgs stage) stage
                runExit sign `shouldBe` ExitFailure 25
                runOut sign `shouldBe` ""
                lines (runErr sign)
                    `shouldSatisfy` any (inOrder (needlesOf fragments))
                signedWitnesses stage `shouldReturn` []
        it
            "passes: bundle check exits 0 and sign writes the witness of the order alone"
            $ withBundle (bundleJson [passing] entries)
            $ \stage -> do
                set <- writeRuleSet (stageDir stage </> "set") rules
                check <- checkStage (Just set) stage
                packagePassOf set check
                sign <- signStage (Just set) (vaultArgs stage) stage
                runExit sign `shouldBe` ExitSuccess
                signedWitnesses stage
                    `shouldReturn` [hexOf (identityOf passing) <> ".witness"]
        it
            "is refused for missing input evidence when the same transactions are version 1"
            $ withBundle (bundleJsonV1 [firing])
            $ \stage -> do
                set <- writeRuleSet (stageDir stage </> "set") rules
                check <- checkStage (Just set) stage
                runExit check `shouldBe` ExitFailure 22
                runErr check `shouldSatisfy` isInfixOf "resolved-inputs"
                signStage (Just set) (vaultArgs stage) stage
                    >>= (`shouldSatisfy` ((== ExitFailure 25) . runExit))
        it
            "does not fire on an order that spends no treasury output: the rule joins the real input address"
            $ do
                let other = keyProducer 12
                    notTreasury = swapping order other elsewhere
                withBundle (bundleJson [notTreasury] [honestEntry other]) $ \stage -> do
                    set <- writeRuleSet (stageDir stage </> "set") rules
                    check <- checkStage (Just set) stage
                    packagePassOf set check

-- | The three positions each carry their resolved output into the graph.
positions :: String -> Spec
positions treasury =
    describe "every position of a reference carries its resolved output"
        $ forM_
            [ ("spending", "hasInput", \ref -> spendsOnly [ref], [])
            ,
                ( "collateral"
                , "hasCollateralInput"
                , \ref -> (spendsOnly [outRef funded 0]){collateralRefs = [ref]}
                , [honestEntry funded]
                )
            ,
                ( "reference"
                , "hasReferenceInput"
                , \ref -> (spendsOnly [outRef funded 0]){referenceRefs = [ref]}
                , [honestEntry funded]
                )
            ]
        $ \(position, predicate, references, others) -> do
            let producer = treasuryProducer treasury 15
                plain = keyProducer 16
                probe = "at-" <> position
                run' source =
                    withBundle
                        ( bundleJson
                            [targetOf (references (outRef source 0)) []]
                            (honestEntry source : others)
                        )
                        $ \stage -> do
                            let dir = stageDir stage </> "set"
                            set <-
                                writeRuleSet
                                    dir
                                    noRules{specEvidence = ["resolved-inputs"]}
                            writeProbe dir probe (parentOutputAt predicate treasury)
                            checkStage (Just set) stage
            it
                ( position
                    <> ": a treasury output fires the probe, another output does not"
                )
                $ do
                    fired <- run' producer
                    runExit fired `shouldBe` ExitFailure 22
                    runErr fired `shouldSatisfy` isInfixOf (probeMessage probe)
                    quiet <- run' plain
                    packagePass quiet
  where
    funded = produces 17 [keyOutput 4_000_000]

-- | Only the outputs a target references enter its graph.
referencedOnly :: String -> Spec
referencedOnly treasury =
    describe "an output nothing references stays out of the graph" $ do
        let producer =
                produces 13 [keyOutput 9_000_000, treasuryOutput treasury 9_000_000]
            probe = "parent-output-at-treasury"
            run' tx =
                withBundle (bundleJson [tx] [honestEntry producer]) $ \stage -> do
                    let dir = stageDir stage </> "set"
                    set <-
                        writeRuleSet
                            dir
                            noRules{specEvidence = ["resolved-inputs"]}
                    writeProbe dir probe (parentOutputAt "hasInput" treasury)
                    checkStage (Just set) stage
        it "the probe is silent when the treasury output is not referenced" $ do
            run <- run' (targetOf (spendsOnly [outRef producer 0]) [])
            packagePass run
        it
            "the same probe fires when the treasury output is the one referenced (the control)"
            $ do
                run <- run' (targetOf (spendsOnly [outRef producer 1]) [])
                runExit run `shouldBe` ExitFailure 22
                runErr run `shouldSatisfy` isInfixOf (probeMessage probe)
        it "and when both are referenced" $ do
            run <-
                run' (targetOf (spendsOnly [outRef producer 0, outRef producer 1]) [])
            runExit run `shouldBe` ExitFailure 22
            runErr run `shouldSatisfy` isInfixOf (probeMessage probe)

-- | A producer is evidence: no shape sees it as a transaction, and it is never signed.
producersAreEvidence :: Spec
producersAreEvidence =
    describe "a producer is not a signing target" $ do
        let markerInput = fundingN 21
            marked = invalidated (producesAtFee 21 7 [keyOutput 30_000_000])
            probes =
                [ ("invalid", "$this cardano:isValid false .")
                , ("fee-seven", "$this cardano:hasFee 7 .")
                ,
                    ( "spends-funding"
                    , "$this cardano:hasInput ?i . ?i cardano:txOutRef \""
                        <> refText markerInput
                        <> "\" ."
                    )
                ]
            withProbes bundle action =
                withBundle bundle $ \stage -> do
                    let dir = stageDir stage </> "set"
                    set <-
                        writeRuleSet
                            dir
                            noRules
                    forM_ probes (uncurry (writeProbe dir))
                    action stage set
            spender = targetOf (spendsOnly [outRef marked 0]) []
        it
            "no shape fires on the witnesses, the validity flag, the fee or the inputs of a producer, and only the target is signed"
            $ withProbes (bundleJson [spender] [honestEntry marked])
            $ \stage set -> do
                check <- checkStage (Just set) stage
                packagePassOf set check
                sign <- signStage (Just set) (vaultArgs stage) stage
                runExit sign `shouldBe` ExitSuccess
                signedWitnesses stage
                    `shouldReturn` [hexOf (identityOf spender) <> ".witness"]
        it
            "the same probes fire when that transaction is a signing target of a version 1 bundle (the control)"
            $ withProbes (bundleJsonV1 [marked])
            $ \stage set -> do
                check <- checkStage (Just set) stage
                runExit check `shouldBe` ExitFailure 22
                forM_ probes $ \(name, _) ->
                    runErr check `shouldSatisfy` isInfixOf (probeMessage name)

-- | A resolved output at a configured script is typed like the target's own.
typedEvidence :: String -> Spec
typedEvidence order =
    describe "typed-datums over the outputs the inputs resolve to" $ do
        let rules = selfSwapRules order
            run' producer = do
                let spender = targetOf (spendsOnly [outRef producer 0]) []
                withBundle (bundleJson [spender] [honestEntry producer]) $ \stage -> do
                    set <- writeRuleSet (stageDir stage </> "set") rules
                    checkStage (Just set) stage
            at datum =
                scriptOutputAt (hexBytes order) 5_000_000 & datumTxOutL .~ datum
        it "accepts a resolved output whose inline datum the blueprint types" $ do
            run <- run' (produces 31 [orderOutput order (orderDatum elsewhere)])
            packagePass run
        it
            "refuses a resolved output whose inline datum the blueprint does not decode"
            $ do
                run <- run' (produces 32 [at (inlineDatum badOrder)])
                runExit run `shouldBe` ExitFailure 22
                runErr run `shouldSatisfy` isInfixOf "typed-datums"
        it
            "refuses a datum hash, though the producer's witness set carries the datum"
            $ do
                let datum = orderDatum elsewhere
                    producer = withDatumWitness datum (produces 33 [at (hashedDatum datum)])
                run <- run' producer
                runExit run `shouldBe` ExitFailure 22
                runErr run `shouldSatisfy` isInfixOf "typed-datums"
                runErr run `shouldSatisfy` isInfixOf "not carried"

-- | The signer's view shows one input row per spending input.
inputRows :: Spec
inputRows =
    describe "the signer's view shows the inputs" $
        forM_ [("with a rule set", True), ("without one", False)] $ \(label, ruled) ->
            it label $ do
                let one = produces 41 [keyOutput 50_000_000, keyOutput 7_000_000]
                    two = produces 42 [keyOutput 9_000_000]
                    spender =
                        targetOf
                            (spendsOnly [outRef one 1, outRef two 0])
                            []
                    expected =
                        resolvedAssetFlow
                            (outputsOfBodies [one, two])
                            spender
                withBundle (bundleJson [spender] [honestEntry one, honestEntry two]) $ \stage -> do
                    set <-
                        if ruled
                            then do
                                let dir = stageDir stage </> "set"
                                path <- writeRuleSet dir noRules
                                writeProbe dir "inert" "$this cardano:hasFee -1 ."
                                pure (Just path)
                            else pure Nothing
                    run <- signStage set (vaultArgs stage) stage
                    runExit run `shouldBe` ExitSuccess
                    let shown = lines (runErr run)
                        inputs = [row | row <- expected, "input\t" `isPrefixOf` row]
                    length inputs `shouldBe` 2
                    forM_ expected $ \row ->
                        length (filter (== ("  " <> row)) shown) `shouldBe` 1
                    length (filter (isPrefixOf "  input\t") shown)
                        `shouldBe` length inputs
                    forM_ inputs $ \row -> row `shouldSatisfy` isInfixOf "\tresolved"

-- | The needles occur in the text, each after the one before.
inOrder :: [String] -> String -> Bool
inOrder [] _ = True
inOrder (needle : more) text =
    case [ drop (length needle) rest | rest <- tails text, needle `isPrefixOf` rest
         ] of
        rest : _ -> inOrder more rest
        [] -> False

-- | An input holding ada and two tokens shows a row for each, once.
multiAssetRows :: Spec
multiAssetRows =
    describe "an input holding several assets" $
        it "shows one row per asset, each once, with or without a rule set" $ do
            let held =
                    mkBasicTxOut
                        (addressOf fixedKey)
                        (maryValue 30_000_000 [((1, 1), 5), ((1, 2), 7)])
                one = produces 43 [held]
                spender = targetOf (spendsOnly [outRef one 0]) []
                expected =
                    resolvedAssetFlow (outputsOfBodies [one]) spender
                inputs = [row | row <- expected, "input\t" `isPrefixOf` row]
            length inputs `shouldBe` 3
            withBundle (bundleJson [spender] [honestEntry one]) $ \stage -> do
                run <- signStage Nothing (vaultArgs stage) stage
                runExit run `shouldBe` ExitSuccess
                let shown = lines (runErr run)
                forM_ expected $ \row ->
                    length (filter (== ("  " <> row)) shown) `shouldBe` 1
                length (filter (isPrefixOf "  input\t") shown) `shouldBe` 3

{- | An output the graph cannot hold matters only when something refers to
it: at an index nothing references it changes nothing, and referenced it
is named.
-}
byronEvidence :: String -> Spec
byronEvidence order =
    describe "a producer paying a Byron address" $ do
        it "does not change the outcome when no input references that output" $ do
            treasury <- treasuryHash
            let producer =
                    produces
                        44
                        [ treasuryOutput treasury 100_000_000
                        , byronTxOut 2_000_000
                        ]
                passing = swapping order producer (hexBytes treasury)
                firing = swapping order producer elsewhere
            withBundle (bundleJson [firing] [honestEntry producer]) $ \stage -> do
                set <-
                    writeRuleSet (stageDir stage </> "set") (selfSwapRules order)
                fragments <- messageFragments selfSwapRule
                check <- checkStage (Just set) stage
                runExit check `shouldBe` ExitFailure 22
                lines (runErr check)
                    `shouldSatisfy` any (inOrder (needlesOf fragments))
            withBundle (bundleJson [passing] [honestEntry producer]) $ \stage -> do
                set <-
                    writeRuleSet (stageDir stage </> "set") (selfSwapRules order)
                check <- checkStage (Just set) stage
                packagePassOf set check
                sign <- signStage (Just set) (vaultArgs stage) stage
                runExit sign `shouldBe` ExitSuccess
                signedWitnesses stage
                    `shouldReturn` [hexOf (identityOf passing) <> ".witness"]
        it "is refused, naming the output, when an input references it" $ do
            treasury <- treasuryHash
            let producer =
                    produces
                        45
                        [ treasuryOutput treasury 100_000_000
                        , byronTxOut 2_000_000
                        ]
                spender = targetOf (spendsOnly [outRef producer 1]) []
            withBundle (bundleJson [spender] [honestEntry producer]) $ \stage -> do
                set <-
                    writeRuleSet (stageDir stage </> "set") (selfSwapRules order)
                check <- checkStage (Just set) stage
                runExit check `shouldSatisfy` (/= ExitSuccess)
                runErr check
                    `shouldSatisfy` isInfixOf
                        (hexOf (identityOf producer) <> "#1")
                runErr check `shouldSatisfy` isInfixOf "Byron"
        it
            "leaves the rows of the other inputs when a reference input is paid to a Byron address"
            $ do
                let one = produces 46 [keyOutput 50_000_000]
                    byron = produces 47 [byronTxOut 2_000_000]
                    spender =
                        targetOf
                            (spendsOnly [outRef one 0])
                                { referenceRefs = [outRef byron 0]
                                }
                            []
                    expected =
                        resolvedAssetFlow (outputsOfBodies [one]) spender
                withBundle (bundleJson [spender] [honestEntry one, honestEntry byron]) $ \stage -> do
                    run <- signStage Nothing (vaultArgs stage) stage
                    runExit run `shouldBe` ExitSuccess
                    let shown = lines (runErr run)
                    forM_ [row | row <- expected, "input\t" `isPrefixOf` row] $ \row ->
                        length (filter (== ("  " <> row)) shown) `shouldBe` 1
                    length
                        [ l
                        | l <- shown
                        , ("  input " <> refText (outRef byron 0) <> ": Byron address ")
                            `isPrefixOf` l
                        , ", 2.000000 ADA" `isSuffixOf` l
                        ]
                        `shouldBe` 1

{- | A shape that selects by a predicate also finds the evidence of a
producer: the result says so, naming the producer, and refuses like any
other; a shape that selects by a predicate only the target carries never
does.
-}
predicateFocus :: Spec
predicateFocus =
    describe "a shape selecting by a predicate" $
        it "reports a focus on producer evidence as such, and refuses" $ do
            let producer = produces 48 [keyOutput 50_000_000]
                spender = targetOf (spendsOnly [outRef producer 0]) []
                label = "focus is producer evidence, not a signing target"
            withBundle (bundleJson [spender] [honestEntry producer]) $ \stage -> do
                let dir = stageDir stage </> "set"
                set <- writeRuleSet dir noRules
                writeProbeOn
                    dir
                    "by-output"
                    "cardano:hasOutput"
                    "$this cardano:hasTxId ?t ."
                writeProbeOn
                    dir
                    "by-fee"
                    "cardano:hasFee"
                    "$this cardano:hasTxId ?t ."
                check <- checkStage (Just set) stage
                runExit check `shouldBe` ExitFailure 22
                let found = lines (runErr check)
                    on name = [l | l <- found, probeMessage name `isInfixOf` l]
                    producerEvidence = [l | l <- on "by-output", label `isInfixOf` l]
                length producerEvidence `shouldBe` 1
                producerEvidence
                    `shouldSatisfy` all (isInfixOf (hexOf (identityOf producer)))
                length (on "by-output") `shouldBe` 2
                length (on "by-fee") `shouldBe` 1
                on "by-fee" `shouldSatisfy` (not . any (isInfixOf label))
                sign <- signStage (Just set) (vaultArgs stage) stage
                runExit sign `shouldBe` ExitFailure 25
                signedWitnesses stage `shouldReturn` []

-- | A rule set that needs the inputs, holding a shape that never fires.
inertRules :: FilePath -> IO FilePath
inertRules dir = do
    set <- writeRuleSet dir noRules{specEvidence = ["resolved-inputs"]}
    writeProbe dir "inert" "$this cardano:hasFee -1 ."
    pure set

{- | A referenced output at a Byron address cannot enter the rule graph:
with rules the bundle is refused for each position, naming the reference;
without rules the view names the reference, the address and what it holds,
and signing goes on, for `bundle check` and `sign` alike.
-}
byronReferenced :: String -> Spec
byronReferenced order =
    describe "a referenced output at a Byron address" $ do
        let held = byronTxOut 2_000_000
            byron = produces 51 [held]
            one = produces 52 [keyOutput 50_000_000]
            ref = outRef byron 0
            refusal = refText ref <> ": Byron address: cannot enter the rule graph"
            -- what the view says, with the address taken from the output
            -- the producer pays
            viewed =
                "  input "
                    <> refText ref
                    <> ": Byron address byron:"
                    <> hexOf (serialiseAddr (held ^. addrTxOutL))
                    <> " (unnamed), 2.000000 ADA"
            byronPositions =
                [
                    ( "spending input"
                    , targetOf (spendsOnly [ref]) []
                    , [honestEntry byron]
                    )
                ,
                    ( "collateral input"
                    , targetOf
                        (spendsOnly [outRef one 0]){collateralRefs = [ref]}
                        []
                    , [honestEntry byron, honestEntry one]
                    )
                ,
                    ( "reference input"
                    , targetOf
                        (spendsOnly [outRef one 0]){referenceRefs = [ref]}
                        []
                    , [honestEntry byron, honestEntry one]
                    )
                ]
        forM_ byronPositions $ \(position, target, entries) -> do
            it
                ( "with rules, a "
                    <> position
                    <> " is refused by check and by sign, naming the reference"
                )
                $ withBundle (bundleJson [target] entries)
                $ \stage -> do
                    set <- inertRules (stageDir stage </> "set")
                    check <- checkStage (Just set) stage
                    runExit check `shouldSatisfy` (/= ExitSuccess)
                    runErr check `shouldSatisfy` isInfixOf refusal
                    sign <- signStage (Just set) (vaultArgs stage) stage
                    runExit sign `shouldSatisfy` (/= ExitSuccess)
                    runErr sign `shouldSatisfy` isInfixOf refusal
                    signedWitnesses stage `shouldReturn` []
            it
                ( "without rules, a "
                    <> position
                    <> " is named exactly in the view, and check and sign succeed"
                )
                $ withBundle (bundleJson [target] entries)
                $ \stage -> do
                    check <- checkStage Nothing stage
                    noRulesPass check
                    runOut check `shouldSatisfy` isPrefixOf "ok: "
                    sign <- signStage Nothing (vaultArgs stage) stage
                    runExit sign `shouldBe` ExitSuccess
                    length (filter (== viewed) (lines (runErr sign))) `shouldBe` 1
                    signedWitnesses stage
                        `shouldReturn` [hexOf (identityOf target) <> ".witness"]
        it "holding a token, the view names the token and its quantity too" $ do
            let tokens =
                    mkBasicTxOut
                        byronAddress
                        (maryValue 2_000_000 [((1, 1), 5)])
                holder = produces 53 [tokens]
                target = targetOf (spendsOnly [outRef holder 0]) []
            withBundle (bundleJson [target] [honestEntry holder]) $ \stage -> do
                run <- signStage Nothing (vaultArgs stage) stage
                runExit run `shouldBe` ExitSuccess
                let prefix =
                        "  input "
                            <> refText (outRef holder 0)
                            <> ": Byron address byron:"
                            <> hexOf (serialiseAddr byronAddress)
                            <> " (unnamed), 2.000000 ADA, 5 "
                [line] <- pure [l | l <- lines (runErr run), prefix `isPrefixOf` l]
                drop (length prefix) line `shouldSatisfy` isInfixOf "."
        describe "and the target pays a Byron address itself" $ do
            let target = targetOf (spendsOnly [ref]) [byronTxOut 2_000_000]
            it
                "without rules, the input is named beside the diagnostic and signing goes on"
                $ withBundle (bundleJson [target] [honestEntry byron])
                $ \stage -> do
                    check <- checkStage Nothing stage
                    noRulesPass check
                    sign <- signStage Nothing (vaultArgs stage) stage
                    runExit sign `shouldBe` ExitSuccess
                    let shown = lines (runErr sign)
                    length (filter (== viewed) shown) `shouldBe` 1
                    shown `shouldSatisfy` any (isInfixOf "asset flow cannot be shown")
                    signedWitnesses stage
                        `shouldReturn` [hexOf (identityOf target) <> ".witness"]
            it
                "with rules, the reference is named beside the refusal of the output"
                $ withBundle (bundleJson [target] [honestEntry byron])
                $ \stage -> do
                    set <- inertRules (stageDir stage </> "set")
                    check <- checkStage (Just set) stage
                    runExit check `shouldSatisfy` (/= ExitSuccess)
                    runErr check `shouldSatisfy` isInfixOf refusal
                    runErr check
                        `shouldSatisfy` isInfixOf "an output is paid to a Byron address"
                    sign <- signStage (Just set) (vaultArgs stage) stage
                    runExit sign `shouldSatisfy` (/= ExitSuccess)
                    runErr sign `shouldSatisfy` isInfixOf refusal
                    signedWitnesses stage `shouldReturn` []
        describe
            "and a Byron collateral return at a position nothing references"
            $ do
                treasury <- runIO treasuryHash
                let base = treasuryProducer treasury 54
                    producer =
                        base
                            & bodyTxL . collateralReturnTxBodyL
                                .~ SJust (byronTxOut 2_000_000)
                    passing = swapping order producer (hexBytes treasury)
                    firing = swapping order producer elsewhere
                it
                    "with rules, the self-swap fires on the one and passes the other, by check and by sign"
                    $ do
                        withBundle (bundleJson [firing] [honestEntry producer]) $ \stage -> do
                            set <- writeRuleSet (stageDir stage </> "set") (selfSwapRules order)
                            check <- checkStage (Just set) stage
                            runExit check `shouldBe` ExitFailure 22
                            sign <- signStage (Just set) (vaultArgs stage) stage
                            runExit sign `shouldBe` ExitFailure 25
                            signedWitnesses stage `shouldReturn` []
                        withBundle (bundleJson [passing] [honestEntry producer]) $ \stage -> do
                            set <- writeRuleSet (stageDir stage </> "set") (selfSwapRules order)
                            check <- checkStage (Just set) stage
                            packagePassOf set check
                            sign <- signStage (Just set) (vaultArgs stage) stage
                            runExit sign `shouldBe` ExitSuccess
                            signedWitnesses stage
                                `shouldReturn` [hexOf (identityOf passing) <> ".witness"]
                it "without rules, check and sign succeed" $
                    withBundle (bundleJson [passing] [honestEntry producer]) $ \stage -> do
                        check <- checkStage Nothing stage
                        noRulesPass check
                        sign <- signStage Nothing (vaultArgs stage) stage
                        runExit sign `shouldBe` ExitSuccess
                        signedWitnesses stage
                            `shouldReturn` [hexOf (identityOf passing) <> ".witness"]

{- | What only the evidence of a producer introduces is labelled whatever
node it is, and nothing of it is a transaction by class.
-}
evidenceNodes :: Spec
evidenceNodes =
    describe "the nodes of producer evidence" $ do
        let label = "focus is producer evidence, not a signing target"
            datumOut =
                keyOutput 50_000_000
                    & datumTxOutL .~ inlineDatum (orderDatum elsewhere)
            producer = produces 56 [datumOut]
            spender = targetOf (spendsOnly [outRef producer 0]) []
            checked probes = withBundle (bundleJson [spender] [honestEntry producer]) $
                \stage -> do
                    let dir = stageDir stage </> "set"
                    set <- writeRuleSet dir noRules
                    forM_ probes $ \(name, target, query) ->
                        writeProbeOn dir name target query
                    check <- checkStage (Just set) stage
                    runExit check `shouldBe` ExitFailure 22
                    pure (lines (runErr check))
        it "labels the datum of a referenced output, naming the producer" $ do
            found <-
                checked [("by-hash", "cardano:hasHash", "$this a cardano:Datum .")]
            let producerId = hexOf (identityOf producer)
                spenderId = hexOf (identityOf spender)
                on = [l | l <- found, probeMessage "by-hash" `isInfixOf` l]
                -- the nodes of the producer's own transaction
                ofProducer = [l | l <- on, ("focus _:" <> producerId) `isInfixOf` l]
                labelled = [l | l <- on, label `isInfixOf` l]
            -- one line for the producer's datum, with the label and the
            -- producer's transaction; the library may add datum nodes
            -- elsewhere in the graph, which this example does not count
            length ofProducer `shouldBe` 1
            ofProducer `shouldSatisfy` all (isInfixOf label)
            -- the transaction the label names, in its own field, apart from
            -- the focus: the producer's, never the spender's
            let named l =
                    [ takeWhile (/= ')') (drop (length needle) rest)
                    | rest <- tails l
                    , needle `isPrefixOf` rest
                    ]
                needle = label <> " (transaction "
            concatMap named ofProducer `shouldBe` [producerId]
            concatMap named ofProducer `shouldNotContain` [spenderId]
            -- no line on a node of producer evidence lacks the label
            labelled `shouldBe` ofProducer
        it
            "carries no transaction class: a class-anchored query finds the target alone"
            $ do
                found <-
                    checked
                        [("by-class", "cardano:hasOutput", "$this a cardano:Transaction .")]
                let on = [l | l <- found, probeMessage "by-class" `isInfixOf` l]
                length on `shouldBe` 1
                on `shouldSatisfy` all (isInfixOf (hexOf (identityOf spender)))
                on
                    `shouldSatisfy` (not . any (isInfixOf (hexOf (identityOf producer))))
                on `shouldSatisfy` (not . any (isInfixOf label))
