{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitSummarySpec
Description : At a terminal submit prints a summary, anywhere else the JSON receipt
License     : Apache-2.0

A person who runs @submit@ at a terminal reads a summary, one fact per
line; a script that reads standard output gets the JSON receipt it
always got, byte for byte. The summary is checked against the JSON
receipt of the same run, read from the file of @--receipt@: the facts
the summary must show are taken from that file, not typed here, and the
run is made over three chained transactions so that the order of the
lines is a fact too.

The terminal is told to the command by the seam it calls with what it
detected, and again, once, by a pseudo terminal that stands in place of
standard output, and one that stands in place of standard error only.
-}
module Cardano.Wallet.Tools.Wallet.SubmitSummarySpec (spec) where

import Control.Monad (when)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import GHC.IO.Handle (hDuplicateTo)
import Support.Chain
import Support.Ledger (hexTextOf)
import Support.Receipts (threeChainedJson)
import Support.Terminal (Outcome (..), onTerminalOn)
import System.Directory (listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), openFile, stderr, stdout)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitSummary: a summary at a terminal, the JSON elsewhere"
        $ do
            summaryAtATerminal
            jsonUnchanged
            jsonOption
            terminalDetectedHonestly

-- * summary-at-a-terminal

summaryAtATerminal :: Spec
summaryAtATerminal = describe "summary-at-a-terminal" $ do
    it
        "prints the outcome, the hash of the bundle file and a line for each transaction in the bundle's order, and no JSON"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            (code, out, receipt) <- atTerminal s []
            code `shouldBe` ExitSuccess
            lines out `shouldBe` summaryOf receipt
            -- the facts are the run's own: the hash of the file as it is on
            -- disk and the transactions of the bundle, in its order
            lines out
                `shouldSatisfy` elem
                    ("bundle: " <> T.unpack (hexTextOf (blake2b256 (scBundleBytes s))))
            [identity | (identity, _) <- outcomesOf receipt]
                `shouldBe` map idText (scTxs s)
            length (lines out) `shouldBe` 2 + length (scTxs s)
            out `shouldSatisfy` (not . ("{" `isInfixOf`))
    it
        "says how a confirmed transaction came to be on the chain, sent or found"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            _ <- runSubmitOnTerminal False (scFake s) (submitArgs s)
            (code, out, receipt) <- atTerminal s []
            code `shouldBe` ExitSuccess
            lines out `shouldBe` summaryOf receipt
            length (filter ("(found)" `isInfixOf`) (lines out)) `shouldBe` 3
    it
        "gives the point of a confirmed transaction: its slot and its confirmations"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 2))
            (_, out, receipt) <- atTerminal s []
            lines out `shouldBe` summaryOf receipt
            -- the count is the chain's, not a constant: two confirmations
            mapM_
                ( \l -> do
                    l `shouldSatisfy` isInfixOf "slot 100"
                    l `shouldSatisfy` isInfixOf "confirmations 2"
                )
                [l | l <- lines out, "transaction " `isInfixOf` l]
    it
        "a run at a terminal with no --receipt prints the summary of the run, not its JSON"
        $ withScenario
        $ \a -> withScenario $ \b -> do
            -- the facts come from the JSON of an identical run
            fakeSetPlans (scFake a) (replicate 3 (Accept 2))
            (_, _, receipt) <- atFile False a
            fakeSetPlans (scFake b) (replicate 3 (Accept 2))
            (code, out, _) <-
                runSubmitOnTerminal True (scFake b) (submitArgs b)
            code `shouldBe` ExitSuccess
            lines out `shouldBe` summaryOf receipt
            out `shouldSatisfy` (not . ("{" `isInfixOf`))
    it
        "a stopped run at a terminal with no --receipt prints its summary, with the reason"
        $ withScenario
        $ \a -> withScenario $ \b -> do
            let plans = [Accept 0, Unknown "the relay did not answer" False]
            fakeSetPlans (scFake a) plans
            (_, _, receipt) <- atFile False a
            fakeSetPlans (scFake b) plans
            (code, out, _) <-
                runSubmitOnTerminal True (scFake b) (submitArgs b)
            code `shouldBe` ExitFailure 15
            lines out `shouldBe` summaryOf receipt
            out `shouldSatisfy` isInfixOf "reason: "
    it
        "a run that stopped shows its reason, the transaction it sent with an unknown outcome and the ones it did not send"
        $ withScenario
        $ \s -> do
            fakeSetPlans
                (scFake s)
                [Accept 0, Unknown "the relay did not answer" False]
            (code, out, receipt) <- atTerminal s []
            code `shouldBe` ExitFailure 15
            lines out `shouldBe` summaryOf receipt
            map snd (outcomesOf receipt)
                `shouldBe` ["confirmed", "sent-unknown", "not-sent"]
            take 2 (lines out) `shouldSatisfy` isInfixOf ["outcome: partial"]
            out `shouldSatisfy` isInfixOf "reason: "
    it "a transaction the ledger refused is told as refused" $
        withScenario $ \s -> do
            fakeSetPlans
                (scFake s)
                [Accept 0, Reject "BadInputsUTxO the input is spent"]
            (code, out, receipt) <- atTerminal s []
            code `shouldBe` ExitFailure 11
            lines out `shouldBe` summaryOf receipt
            map snd (outcomesOf receipt)
                `shouldBe` ["confirmed", "refused", "not-sent"]
    it
        "a run refused before it sent anything shows its reason, and no JSON"
        $ withScenario
        $ \s -> do
            files <- listDirectory (scWitnessDir s)
            mapM_ (removeFile . (scWitnessDir s </>)) (take 1 files)
            (code, out, receipt) <- atTerminal s []
            code `shouldBe` ExitFailure 10
            sentIds (scFake s) `shouldReturn` []
            lines out `shouldBe` summaryOf receipt
            out `shouldSatisfy` isInfixOf "reason: "
            out `shouldSatisfy` (not . ("{" `isInfixOf`))
    it
        "a transaction accepted and never seen is told as sent with an unknown outcome"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) [Accept 0, AcceptNeverLands]
            (code, out, receipt) <- atTerminal s ["--confirm-timeout", "1"]
            code `shouldBe` ExitFailure 13
            lines out `shouldBe` summaryOf receipt
            map snd (outcomesOf receipt)
                `shouldBe` ["confirmed", "sent-unknown", "not-sent"]

-- * json-unchanged

jsonUnchanged :: Spec
jsonUnchanged = describe "json-unchanged" $ do
    it
        "with standard output not a terminal, standard output is the JSON receipt, one line, and the file of --receipt holds the same bytes"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            (code, out, _) <-
                runSubmitOnTerminal
                    False
                    (scFake s)
                    (submitArgs s <> ["--receipt", path])
            code `shouldBe` ExitSuccess
            written <- BC.unpack <$> BS.readFile path
            out `shouldBe` written
            -- and they are the bytes of the base, not only each other's
            golden <- BC.unpack <$> threeChainedJson
            out `shouldBe` golden
            written `shouldBe` golden
    it
        "at a terminal the file of --receipt holds the very bytes a run with standard output not a terminal prints"
        $ do
            piped <- withScenario $ \s -> do
                fakeSetPlans (scFake s) (replicate 3 (Accept 1))
                (_, out, _) <- runSubmitOnTerminal False (scFake s) (submitArgs s)
                pure out
            (copied, shown) <- withScenario $ \s -> do
                fakeSetPlans (scFake s) (replicate 3 (Accept 1))
                let path = scDir s </> "receipt.json"
                (_, out, _) <-
                    runSubmitOnTerminal
                        True
                        (scFake s)
                        (submitArgs s <> ["--receipt", path])
                written <- BC.unpack <$> BS.readFile path
                pure (written, out)
            copied `shouldBe` piped
            -- the control: what a terminal is shown is not those bytes
            shown `shouldNotBe` piped
    it
        "a run that stopped prints its JSON receipt, as before, with its status"
        $ withScenario
        $ \s -> do
            fakeSetPlans
                (scFake s)
                [Accept 0, Reject "BadInputsUTxO the input is spent"]
            (code, out, _) <- runSubmitOnTerminal False (scFake s) (submitArgs s)
            code `shouldBe` ExitFailure 11
            receipt <- receiptOf out
            map snd (outcomesOf receipt)
                `shouldBe` ["confirmed", "refused", "not-sent"]
    it
        "a receipt copy that cannot be completed still ends with status 26 at a terminal, standard output the whole JSON receipt and standard error naming the file"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            (code, out, err) <-
                runSubmitOnTerminalWith
                    True
                    withNoFileWrites
                    (scFake s)
                    (submitArgs s <> ["--receipt", path])
            code `shouldBe` ExitFailure 26
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
            -- the copy was not made, so nothing may depend on the summary:
            -- standard output is the whole JSON receipt, the bytes of the base
            golden <- BC.unpack <$> threeChainedJson
            out `shouldBe` golden
            err `shouldSatisfy` isInfixOf path
    it
        "a run that stopped, whose receipt copy cannot be completed, prints the whole JSON receipt at a terminal too"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) [Accept 0, Unknown "no answer" False]
            let path = scDir s </> "receipt.json"
            (code, out, err) <-
                runSubmitOnTerminalWith
                    True
                    withNoFileWrites
                    (scFake s)
                    (submitArgs s <> ["--receipt", path])
            code `shouldBe` ExitFailure 15
            receipt <- receiptOf out
            map snd (outcomesOf receipt)
                `shouldBe` ["confirmed", "sent-unknown", "not-sent"]
            out `shouldSatisfy` isInfixOf "\"claims\":"
            err `shouldSatisfy` isInfixOf path
    it
        "a receipt copy that cannot be completed puts the whole JSON receipt on standard output first, even when standard error then fails, and ends with status 26"
        $ withScenarioOf
            [10000, 10000, 10000]
            ( \fake ->
                -- the witness files were named; once the last transaction is
                -- sent standard error is gone, and the diagnostic that names
                -- the receipt file fails
                fake{fsAfterSubmission = \sent -> when (sent == 3) closeStandardError}
            )
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            (code, out, _) <-
                runSubmitOnTerminalWith
                    True
                    (restoringStandardError . withNoFileWrites)
                    (scFake s)
                    (submitArgs s <> ["--receipt", path])
            code `shouldBe` ExitFailure 26
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
            golden <- BC.unpack <$> threeChainedJson
            out `shouldBe` golden

-- * json-option

jsonOption :: Spec
jsonOption = describe "json-option" $ do
    it
        "--json at a terminal prints the JSON receipt, the same bytes as the file of --receipt"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            (code, out, _) <-
                runSubmitOnTerminal
                    True
                    (scFake s)
                    (submitArgs s <> ["--json", "--receipt", path])
            code `shouldBe` ExitSuccess
            written <- BC.unpack <$> BS.readFile path
            out `shouldBe` written
            golden <- BC.unpack <$> threeChainedJson
            out `shouldBe` golden
            length (lines out) `shouldBe` 1
            receipt <- receiptOf out
            map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
    it "--json with standard output not a terminal changes nothing" $
        withScenario $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            (code, out, _) <-
                runSubmitOnTerminal False (scFake s) (submitArgs s <> ["--json"])
            code `shouldBe` ExitSuccess
            receipt <- receiptOf out
            map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"

-- * terminal-detected-honestly

terminalDetectedHonestly :: Spec
terminalDetectedHonestly = describe "terminal-detected-honestly" $ do
    it "standard output on a terminal: the summary is shown on it" $
        withScenario $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            shown <-
                onTerminalOn [stdout] [] $ do
                    quietStandardError
                    code <-
                        runSubmitUncaptured
                            (scFake s)
                            (submitArgs s <> ["--receipt", path])
                    pure (show code)
            outcomeResult shown `shouldBe` show ExitSuccess
            receipt <- jsonOf path
            lines (withoutReturns (outcomeTerminal shown))
                `shouldBe` summaryOf receipt
    it
        "standard error on a terminal and standard output not: the JSON receipt, whatever standard error is"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            shown <-
                onTerminalOn [stderr] [] $ do
                    (code, out) <-
                        captureOut
                            ( runSubmitUncaptured
                                (scFake s)
                                (submitArgs s <> ["--receipt", path])
                            )
                    pure (show code, out)
            fst (outcomeResult shown) `shouldBe` show ExitSuccess
            -- the control: standard error was a terminal, it showed what submit says
            outcomeTerminal shown `shouldSatisfy` isInfixOf "witness file:"
            written <- BC.unpack <$> BS.readFile path
            snd (outcomeResult shown) `shouldBe` written
            length (lines (snd (outcomeResult shown))) `shouldBe` 1
    it
        "standard output on a terminal and --json: the JSON receipt is shown on it"
        $ withScenario
        $ \s -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 1))
            let path = scDir s </> "receipt.json"
            shown <-
                onTerminalOn [stdout] [] $ do
                    quietStandardError
                    code <-
                        runSubmitUncaptured
                            (scFake s)
                            (submitArgs s <> ["--json", "--receipt", path])
                    pure (show code)
            outcomeResult shown `shouldBe` show ExitSuccess
            written <- BC.unpack <$> BS.readFile path
            withoutReturns (outcomeTerminal shown) `shouldBe` written

-- * Helpers

{- | Run @submit@ with the command told that standard output is a
terminal, and write the receipt to a file as well: the status, what was
printed, and the JSON receipt of the same run.
-}
atTerminal :: Scenario -> [String] -> IO (ExitCode, String, Value)
atTerminal = runWithCopy True

-- | The same with standard output told not to be a terminal.
atFile :: Bool -> Scenario -> IO (ExitCode, String, Value)
atFile terminal s = runWithCopy terminal s []

runWithCopy
    :: Bool -> Scenario -> [String] -> IO (ExitCode, String, Value)
runWithCopy terminal s extra = do
    let path = scDir s </> ("receipt-" <> show (length extra) <> ".json")
    (code, out, _) <-
        runSubmitOnTerminal
            terminal
            (scFake s)
            (submitArgs s <> extra <> ["--receipt", path])
    receipt <- jsonOf path
    pure (code, out, receipt)

-- | The JSON receipt a file holds.
jsonOf :: FilePath -> IO Value
jsonOf path =
    BS.readFile path >>= either fail pure . eitherDecodeStrict

{- | What the summary must say of a receipt, taken from its JSON: the
outcome, the reason when there is one, the hash of the bundle file, and
for each transaction, in the receipt's order, its identity and outcome
and, when confirmed, how it came to be there and its point.
-}
summaryOf :: Value -> [String]
summaryOf receipt =
    ["outcome: " <> text "outcome" receipt]
        <> ["reason: " <> text "reason" receipt | has "reason" receipt]
        <> ["bundle: " <> text "bundleHash" receipt]
        <> map transaction (transactions receipt)
  where
    transaction entry =
        "transaction "
            <> text "identity" entry
            <> ": "
            <> case text "outcome" entry of
                "confirmed" ->
                    "confirmed ("
                        <> text "how" entry
                        <> ")"
                        <> point entry
                other -> other
    point entry
        | has "chainPoint" entry =
            " at slot "
                <> show (number (field "slot" (field "chainPoint" entry)))
                <> ", confirmations "
                <> show (number (field "confirmations" entry))
        | otherwise = ""
    transactions = \case
        Object o | Just (Array ts) <- KeyMap.lookup "transactions" o -> toList ts
        _ -> []
    has key = \case
        Object o -> KeyMap.member key o
        _ -> False
    field key = \case
        Object o | Just v <- KeyMap.lookup key o -> v
        _ -> Null
    text key v = case field key v of
        String t -> T.unpack t
        _ -> error ("no text " <> show key)
    number v = case v of
        Number n -> truncate (n :: Scientific) :: Integer
        _ -> error "no number"

-- | The text of a terminal shows each line end as a carriage return too.
withoutReturns :: String -> String
withoutReturns = filter (/= '\r')

-- | In a process of its own, standard error goes nowhere.
quietStandardError :: IO ()
quietStandardError =
    openFile "/dev/null" WriteMode >>= \nowhere -> hDuplicateTo nowhere stderr
