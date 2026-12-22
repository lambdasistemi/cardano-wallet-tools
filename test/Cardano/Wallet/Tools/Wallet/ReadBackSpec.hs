{- |
Module      : Cardano.Wallet.Tools.Wallet.ReadBackSpec
Description : A payment the provider accepted is not lost to one failed read
License     : Apache-2.0

After the provider accepts a transaction, @send@ and @submit@ read the
chain until they see it. A read that fails (an exception, or a refusal of
the provider) is not the end of the wait: it is tried again, as "not seen
yet" is, until the transaction is seen or @--confirm-timeout@ runs out.
When it runs out the transaction was accepted and is not seen: status 13,
with the message that says so, the last failure and how to check; status
15 stays for an answer to the submission itself that is not known.

The fake chain fails the reads that come after the first submission, and
only those, so the reads before the send still succeed. Each failure says
its own number, so a message that carries the first failure and not the
last is told apart. The time of every read is taken by the fake chain, on
the monotonic clock, and the waits are judged on those times: the wait
cannot be injected, it is 0.5 seconds in the command, so the smallest
timeout, one second, is used.
-}
module Cardano.Wallet.Tools.Wallet.ReadBackSpec (spec) where

import Cardano.Wallet.Tools.Wallet (exitStatuses)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Support.Chain
import Support.Ledger (hexOf)
import Support.Payment (payee)
import Support.Send
import Support.Wallet (Run (..), viaCwt)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.ReadBack: a failed read is tried again"
        $ do
            submitRetriesAFailedRead
            sendRetriesAFailedRead
            beforeAll todaysSpacing $ do
                submitReportsWhatWasAccepted
                sendReportsWhatWasAccepted
            statusesAreDocumented

-- | The ways a read fails, with how each is told.
failures :: [(String, ReadFailure)]
failures = [("refuses", ReadRefused), ("throws", ReadThrows)]

-- | A chain whose reads after the first submission fail this way, this often.
failing :: ReadFailure -> Maybe Int -> FakeSetup -> FakeSetup
failing how limit f =
    f{fsInclusionFault = Just (InclusionFailsAfterSend how limit)}

-- | The smallest timeout there is, in seconds.
timeoutSeconds :: Double
timeoutSeconds = 1

timeoutArguments :: [String]
timeoutArguments = ["--confirm-timeout", "1"]

submitRetriesAFailedRead :: Spec
submitRetriesAFailedRead =
    describe "submit" $
        forM_ failures $ \(name, how) ->
            it
                ( "a read that "
                    <> name
                    <> " once after the provider accepted is tried again and the transaction is confirmed"
                )
                $ withScenarioOf [10000, 10000, 10000] (failing how (Just 1))
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (code, out, _) <- runSubmit s
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
                    -- the failed read happened, and was followed by another
                    inclusionReadsAfterSend (scFake s) `shouldReturn` 4
                    code `shouldBe` ExitSuccess

sendRetriesAFailedRead :: Spec
sendRetriesAFailedRead =
    describe "send" $
        forM_ failures $ \(name, how) ->
            it
                ( "a read that "
                    <> name
                    <> " once after the provider accepted is tried again and the payment is confirmed: standard output is the transaction id"
                )
                $ withWorld defaultHoldings (failing how (Just 1))
                $ \world -> do
                    (code, out, _) <-
                        runTree
                            world
                            ( sendLine
                                world
                                [recipientText (ask payee 5000000 [])]
                                ["--yes"]
                            )
                    ids <- submissions world
                    length ids `shouldBe` 1
                    lines out `shouldBe` map hexOf ids
                    inclusionReadsAfterSend (worldFake world) `shouldReturn` 2
                    code `shouldBe` ExitSuccess

{- | How long today's wait for a transaction that is not seen yet is
between two reads: measured on the fake chain, for a transaction that is
accepted and never seen, so what a failing provider is held to is today's
wait and not a number written here. The control: it must read more than
once, or nothing can be said of the spacing.
-}
todaysSpacing :: IO Double
todaysSpacing = withScenarioOf [10000, 10000, 10000] id $ \s -> do
    fakeSetPlans (scFake s) [AcceptNeverLands]
    (code, _, _) <-
        runSubmitArgs (scFake s) (submitArgs s <> timeoutArguments)
    code `shouldBe` ExitFailure 13
    gaps <- readGaps (scFake s)
    gaps `shouldSatisfy` (not . null)
    pure (sum gaps / fromIntegral (length gaps))

-- | The time between one read after the first submission and the next.
readGaps :: Fake -> IO [Double]
readGaps fake = do
    reads' <- fakeReadTimes fake
    pure (zipWith (-) (drop 1 reads') reads')

{- | What the reads after the first submission and the end of the run say of
the wait: it reads again, at the spacing of today's wait, no read begins
after the timeout, and the run ends at the timeout, not before and not
after the wait that was under way.
-}
waitWasBounded :: Double -> Fake -> Double -> IO ()
waitWasBounded spacing fake ended = do
    submitted <- fakeSubmitTimes fake
    reads' <- fakeReadTimes fake
    gaps <- readGaps fake
    case submitted of
        [] -> expectationFailure "nothing was submitted"
        first : _ -> do
            -- read again and again, not once and not never
            length reads' `shouldSatisfy` (>= 2)
            -- spaced as today's wait is
            forM_ gaps $ \gap -> abs (gap - spacing) `shouldSatisfy` (< 0.2)
            -- no read begins after the timeout
            forM_ reads' $ \at -> (at - first) `shouldSatisfy` (< timeoutSeconds)
            -- the run ends at the timeout, not before and not a wait later
            (ended - first) `shouldSatisfy` (>= timeoutSeconds)
            (ended - first) `shouldSatisfy` (< timeoutSeconds + 0.4)

{- | The message of a stop with status 13 on standard error: the
transaction, that it was accepted, the last failure and not only the
first, and the advice as a sentence that does not say the reverse.
-}
messageNamesWhatWasAccepted :: String -> String -> Int -> Expectation
messageNamesWhatWasAccepted identity err failed = do
    let told = filter (/= '`') (unwords (lines err))
    failed `shouldSatisfy` (>= 2)
    told `shouldSatisfy` isInfixOf identity
    told `shouldSatisfy` isInfixOf "was accepted"
    told
        `shouldSatisfy` isInfixOf (T.unpack (readFailureReason failed))
    told `shouldSatisfy` isInfixOf "run submit on the bundle again"
    told `shouldSatisfy` isInfixOf "does not send it twice"
    told `shouldNotSatisfy` isInfixOf "not run submit"
    told `shouldNotSatisfy` isInfixOf "sends it twice"

submitReportsWhatWasAccepted :: SpecWith Double
submitReportsWhatWasAccepted =
    describe "submit, when every read fails until the time runs out" $
        forM_ failures $ \(name, how) ->
            it
                ( "reads that "
                    <> name
                    <> " end the run at the timeout with status 13, accepted and not seen, naming the last failure and how to check"
                )
                $ \spacing ->
                    withScenarioOf [10000, 10000, 10000] (failing how Nothing) $ \s -> do
                        fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                        (code, out, err) <-
                            runSubmitArgs
                                (scFake s)
                                (submitArgs s <> timeoutArguments)
                        ended <- getMonotonicTime
                        waitWasBounded spacing (scFake s) ended
                        failed <- inclusionReadsAfterSend (scFake s)
                        forM_ (take 1 (scTxs s)) $ \tx ->
                            messageNamesWhatWasAccepted
                                (T.unpack (idText tx))
                                err
                                failed
                        sentIds (scFake s) `shouldReturn` take 1 (idsOf (scTxs s))
                        receipt <- receiptOf out
                        map snd (outcomesOf receipt)
                            `shouldBe` ["sent-unknown", "not-sent", "not-sent"]
                        code `shouldBe` ExitFailure 13

sendReportsWhatWasAccepted :: SpecWith Double
sendReportsWhatWasAccepted =
    describe "send, when every read fails until the time runs out"
        $ it
            "ends at the timeout with status 13, accepted and not seen, naming the last failure and how to check"
        $ \spacing ->
            withWorld defaultHoldings (failing ReadRefused Nothing) $ \world -> do
                (code, out, err) <-
                    runTree
                        world
                        ( sendLine
                            world
                            [recipientText (ask payee 5000000 [])]
                            ("--yes" : timeoutArguments)
                        )
                ended <- getMonotonicTime
                ids <- submissions world
                length ids `shouldBe` 1
                waitWasBounded spacing (worldFake world) ended
                failed <- inclusionReadsAfterSend (worldFake world)
                forM_ ids $ \identity ->
                    messageNamesWhatWasAccepted (hexOf identity) err failed
                receipt <- receiptOf out
                map snd (outcomesOf receipt) `shouldBe` ["sent-unknown"]
                code `shouldBe` ExitFailure 13

{- | What 13 and 15 cover is said by the table of statuses and by the pages
of both commands, as the same two sentences, and the table says it for
@send@ too. A table that says a run stops on the first failed read, or
that 15 covers a transaction that was accepted, has neither.
-}
statusesAreDocumented :: Spec
statusesAreDocumented =
    describe "the statuses 13 and 15" $ do
        it "the table says what each covers, for send and for submit" $ do
            let said n = [m | (k, m) <- exitStatuses, k == n]
            forM_ [13, 15 :: Int] $ \n -> do
                length (said n) `shouldBe` 1
                forM_ (said n) $ \m -> do
                    m `shouldSatisfy` isInfixOf "send"
                    m `shouldSatisfy` isInfixOf "submit"
            said 13 `shouldSatisfy` all (isInfixOf readAgain)
            said 15 `shouldSatisfy` all (isInfixOf notKnown)
            said 13 `shouldNotSatisfy` any (isInfixOf "first failed read")
        forM_ ["send", "submit"] $ \command ->
            it ("the page of " <> command <> " says what 13 and 15 cover") $ do
                run <- viaCwt [command, "--help"] ""
                runExit run `shouldBe` ExitSuccess
                let page = unwords (lines (runOut run))
                page
                    `shouldSatisfy` isInfixOf ("status 13: " <> accepted <> "; " <> readAgain)
                page `shouldSatisfy` isInfixOf ("status 15: " <> notKnown)
  where
    accepted = "the transaction was accepted and not seen on the chain in time"
    readAgain =
        "a failed read of the chain is tried again until --confirm-timeout runs out"
    notKnown = "the answer to the submission itself failed or was not understood"
