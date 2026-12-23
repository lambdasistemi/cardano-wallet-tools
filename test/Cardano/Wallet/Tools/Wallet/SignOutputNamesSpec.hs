{- |
Module      : Cardano.Wallet.Tools.Wallet.SignOutputNamesSpec
Description : The output rows of the signer's view carry the overlay's names
License     : Apache-2.0

An input row names the overlay entity that declares the payment
credential of its address; an output row has to do the same. The program
is run as a process, and what each row has to say comes from a producer:
the address, the lovelace and the number of assets of every output from
the ledger's decoding of the transaction, the label of a row from the
asset-flow table that the view already names, and the labels of the
treasury from the requirement itself.
-}
module Cardano.Wallet.Tools.Wallet.SignOutputNamesSpec (spec) where

import Cardano.Ledger.Api.Tx (txIdTx)
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle (encodeBundle)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Support.BeforeSigning (asBefore, withoutBlock)
import Support.Ledger
import Support.LocalOverlay
import Support.Offline (outputsSeen)
import Support.RuleRuns (signWith, vaultArgs, withStage)
import Support.Rules (atKeyThenScript, noDatum)
import Support.SignView
import Support.SignViewFlow (adaFigure)
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SignOutputNames: output rows carry the names input rows carry"
        $ do
            packageNames
            localNames
            unnamedOutputs
            otherLines

-- * What the ledger says about the outputs

-- | One output as the ledger decodes it: address, lovelace, assets.
type Out = (Text, Integer, Int)

-- | The row of an output with the given text between the address and the amount.
rowWith :: Int -> Out -> String -> String
rowWith index (address, lovelace, assets) names =
    "  output "
        <> show index
        <> ": "
        <> T.unpack address
        <> names
        <> " "
        <> adaFigure lovelace
        <> " ADA, "
        <> show assets
        <> (if assets == 1 then " asset" else " assets")

{- | The row of an output no overlay names, with the mark of its place in
the signer list when it has one.
-}
bareRow :: Int -> Out -> String -> String
bareRow index out mark = rowWith index out (" (unnamed)" <> mark)

-- | The mark of an address of the signer in the given place.
listed :: Int -> String
listed place = " [bundle signer " <> show place <> "]"

-- | The row of an output the overlay names with the label.
namedRow :: Int -> Out -> String -> String
namedRow index out label = rowWith index out (" (" <> label <> ")")

-- * What the view says

errorLines :: Run -> [String]
errorLines = lines . runErr

-- | The output rows of the view, in order.
outputRows :: Run -> [String]
outputRows = filter (isPrefixOf "  output ") . errorLines

-- | The one output row of the index.
outputRow :: Int -> Run -> String
outputRow index =
    only
        . filter (isPrefixOf ("  output " <> show index <> ": "))
        . errorLines

-- | The words of a row between its head and the amount that ends it.
spellingOf :: Int -> String -> String
spellingOf heads row =
    let ws = drop heads (words row)
    in  unwords (take (length ws - 4) ws)

{- | The address and label the asset-flow table gives an output: the
seventh field of its first row.
-}
flowSpelling :: Int -> Run -> String
flowSpelling index run =
    case [ fields !! 6
         | line <- errorLines run
         , let fields = splitTabs line
         , map (dropWhile (== ' ')) (take 1 fields) == ["output"]
         , length fields > 6
         , fields !! 2 == show index
         ] of
        spelling : _ -> spelling
        [] -> error ("no asset-flow row for output " <> show index)

-- | The labels in the parentheses that follow the address of a spelling.
labelsIn :: String -> [String]
labelsIn spelling = case break (== '(') spelling of
    (_, _ : rest) ->
        map T.unpack (T.splitOn ", " (T.pack (takeWhile (/= ')') rest)))
    _ -> []

splitTabs :: String -> [String]
splitTabs s = case break (== '\t') s of
    (field, _ : rest) -> field : splitTabs rest
    (field, []) -> [field]

-- * The treasury bundle under the package

treasuryOutputs :: IO [Out]
treasuryOutputs = snd . outputsSeen <$> treasuryTransaction

packageNames :: Spec
packageNames = beforeAll treasuryRun
    $ describe
        "output-rows-carry-package-names: the treasury bundle under the internal-movement package"
    $ do
        it "output 0 carries the network compliance treasury" $ \run -> do
            outs <- treasuryOutputs
            length outs `shouldBe` 3
            outputRow 0 run
                `shouldBe` namedRow 0 (firstOf outs) "network_compliance treasury"
        it "output 1 carries the core development treasury" $ \run -> do
            outs <- treasuryOutputs
            outputRow 1 run
                `shouldBe` namedRow 1 (outs !! 1) "core_development treasury"
        it "output 0 is spelled as the inputs from the same address are" $
            \run -> do
                outs <- treasuryOutputs
                let (address, _, _) = firstOf outs
                    inputs =
                        [ row
                        | row <- sectionOf "inputs" (errorLines run)
                        , take 1 (drop 1 (words row)) == [T.unpack address]
                        ]
                length inputs `shouldSatisfy` (> 1)
                forM_ inputs $ \row ->
                    spellingOf 1 row `shouldBe` spellingOf 2 (outputRow 0 run)
        it "every output row is spelled as its asset-flow rows are" $
            \run -> do
                outs <- treasuryOutputs
                length outs `shouldBe` 3
                forM_ (zip [0 ..] ["", "", listed 3]) $ \(index, mark) -> do
                    let flow = flowSpelling index run
                        said
                            | null (labelsIn flow) = flow <> " (unnamed)"
                            | otherwise = flow
                    spellingOf 2 (outputRow index run) `shouldBe` said <> mark

-- * A signer's own overlay

-- | The overlay of the key the stage signs with, named by its address.
payerLocal :: FilePath -> IO FilePath
payerLocal dir =
    writeLocal dir "local.ttl" $
        payerOverlay
            (keyHashBytes fixedKey)
            (addressText (addressOf fixedKey))

-- | A transaction that paid the payer, for the next one to spend.
payerProducer :: ConwayTx
payerProducer = producerOf 1 [keyOutputOf fixedKey 30000000]

-- | The transaction that pays the payer and the application, spending it.
paysFromPayer :: ConwayTx
paysFromPayer =
    withInputs
        [TxIn (txIdTx payerProducer) (TxIx 0)]
        (atKeyThenScript 1 noDatum)

-- | The outputs of the transaction that pays the payer, then the application.
stageOutputs :: [Out]
stageOutputs = snd (outputsSeen (atKeyThenScript 1 noDatum))

localNames :: Spec
localNames =
    describe
        "output-rows-carry-local-names: the payer's own overlay beside a package"
        $ do
            it "the output to the payer carries the local name, marked" $
                withStage [atKeyThenScript 1 noDatum] $ \dir -> do
                    rules <- inertPackage dir
                    local <- payerLocal dir
                    run <- signedWith dir rules (localArg local)
                    runExit run `shouldBe` ExitSuccess
                    let payer@(address, _, _) = firstOf stageOutputs
                    -- the overlay declares the payer's key twice: by its
                    -- address and by its name. The machine row keeps the
                    -- one label it has always given
                    labelsIn (flowSpelling 0 run)
                        `shouldBe` [T.unpack address <> localMark]
                    -- a row a person reads gives the name, and no address
                    outputRow 0 run
                        `shouldBe` rowWith
                            0
                            payer
                            (" (signer.payer [mine])" <> listed 1)
            it "the output is spelled as the input row of the same address is" $
                withStage [paysFromPayer] $ \dir -> do
                    BS.writeFile
                        (dir </> "bundle.json")
                        (encodeBundle (v2Bundle [paysFromPayer] [payerProducer]))
                    rules <- inertPackage dir
                    local <-
                        writeLocal dir "local.ttl" $
                            alsoDeclaring
                                ( payerOverlay
                                    (keyHashBytes fixedKey)
                                    (addressText (addressOf fixedKey))
                                )
                                ( entityOf
                                    "second"
                                    "second.name"
                                    "PaymentKey"
                                    (keyHashBytes fixedKey)
                                )
                    run <- signedWith dir rules (localArg local)
                    runExit run `shouldBe` ExitSuccess
                    let (address, _, _) = firstOf stageOutputs
                        inputs = sectionOf "inputs" (errorLines run)
                    length inputs `shouldBe` 2
                    let input = spellingOf 1 (inputs !! 1)
                    -- more than one label, so a row that keeps only the
                    -- first one is not the input row's
                    length (labelsIn input) `shouldBe` 2
                    take 1 (words input) `shouldBe` [T.unpack address]
                    spellingOf 2 (outputRow 0 run) `shouldBe` input
            it "the output the package names carries its name, not marked" $
                withStage [atKeyThenScript 1 noDatum] $ \dir -> do
                    rules <- inertPackage dir
                    local <- payerLocal dir
                    run <- signedWith dir rules (localArg local)
                    outputRow 1 run
                        `shouldBe` namedRow 1 (stageOutputs !! 1) "ckeri.application"
            it "the output to the payer is bare without the overlay" $
                withStage [atKeyThenScript 1 noDatum] $ \dir -> do
                    rules <- inertPackage dir
                    run <- signedWith dir rules []
                    runExit run `shouldBe` ExitSuccess
                    outputRow 0 run
                        `shouldBe` bareRow 0 (firstOf stageOutputs) (listed 1)
                    outputRow 1 run
                        `shouldBe` namedRow 1 (stageOutputs !! 1) "ckeri.application"

-- * Control: what no overlay names

unnamedOutputs :: Spec
unnamedOutputs =
    describe
        "unnamed-outputs-unchanged: an address no overlay names prints as it did"
        $ do
            it "output 2 of the treasury bundle under the package alone" $ do
                run <- treasuryRun
                outs <- treasuryOutputs
                outputRow 2 run `shouldBe` bareRow 2 (outs !! 2) (listed 3)
            it "every output row of the treasury bundle with no rule set" $ do
                run <- signViewRun Nothing treasuryMagic treasuryBundleFile
                outs <- treasuryOutputs
                outputRows run
                    `shouldBe` [ bareRow index out mark
                               | (index, out, mark) <-
                                    zip3 [0 ..] outs ["", "", listed 3]
                               ]
            it "the output rows of a run with no overlay of any kind" $
                withStage [atKeyThenScript 1 noDatum] $ \dir -> do
                    run <- signWithNoRules dir
                    runExit run `shouldBe` ExitSuccess
                    outputRows run
                        `shouldBe` [ bareRow index out mark
                                   | (index, out, mark) <-
                                        zip3 [0 ..] stageOutputs [listed 1, ""]
                                   ]

-- | @cwt sign@ on the stage with no rule set and no local overlay.
signWithNoRules :: FilePath -> IO Run
signWithNoRules dir = signWith [] dir (vaultArgs dir) []

-- * Control: every other line

notOutputRow :: String -> Bool
notOutputRow = not . isPrefixOf "  output "

otherLines :: Spec
otherLines =
    describe "other-lines-unchanged: only the output rows differ" $ do
        it "the treasury view, but its output rows, is the golden" $ do
            run <- treasuryRun
            expected <- readFile treasuryGoldenFile
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            view <- asBefore (runErr run)
            filter notOutputRow (lines view)
                `shouldBe` filter notOutputRow (lines expected)
        it
            "the view with the local overlay, but its output rows, is the golden"
            $ withStage [atKeyThenScript 1 noDatum]
            $ \dir -> do
                rules <- inertPackage dir
                local <- payerLocal dir
                digest <- sha256Hex <$> BS.readFile local
                run <-
                    signedWith dir rules (["--out", dir </> "out"] <> localArg local)
                expected <- golden "view-with-local.golden.txt"
                runExit run `shouldBe` ExitSuccess
                view <- withoutBlock (normalised dir digest (runErr run))
                filter notOutputRow (lines view)
                    `shouldBe` filter notOutputRow (lines expected)

-- | The first of a list that has one.
firstOf :: [a] -> a
firstOf = \case
    x : _ -> x
    [] -> error "SignOutputNamesSpec: no first element"
