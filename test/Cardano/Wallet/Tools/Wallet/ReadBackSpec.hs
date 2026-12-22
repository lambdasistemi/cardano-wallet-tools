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
last is told apart.

The waits are judged on a clock the spec moves itself, handed to the
command as the clock and the sleep of its wait: nothing is waited for. The
fake chain stamps every submission and every read with that clock, and what
the command asked to sleep is read back, so the pause after a failed read,
the last read that fits before the deadline and the moment the run stops
are compared with numbers written here, not with another run of the same
command.
-}
module Cardano.Wallet.Tools.Wallet.ReadBackSpec (spec) where

import Cardano.Wallet.Tools.Wallet (exitStatuses)
import Control.Monad (forM_, when)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Data.Text qualified as T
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
            theWaitIsBounded
            theDeadlineIsKept
            theFailureIsNotTheLastRead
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

-- | A chain that stamps what it answers with the clock of the spec.
stamped :: FakeClock -> FakeSetup -> FakeSetup
stamped clock f = f{fsClock = fakeClockNow clock}

-- | The pause between two reads of the chain, in microseconds: today's.
pause :: Int
pause = 500000

-- | @--confirm-timeout 1@, in microseconds.
timeoutMicroseconds :: Int
timeoutMicroseconds = 1000000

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
                $ do
                    clock <- newFakeClock
                    withScenarioOf
                        [10000, 10000, 10000]
                        (failing how (Just 1) . stamped clock)
                        $ \s -> do
                            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                            (code, out, _) <-
                                runSubmitWaiting
                                    (fakeWaiting clock)
                                    (scFake s)
                                    (submitArgs s)
                            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
                            receipt <- receiptOf out
                            map snd (outcomesOf receipt)
                                `shouldBe` replicate 3 "confirmed"
                            -- the failed read happened, and another followed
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
                $ do
                    clock <- newFakeClock
                    withWorld
                        defaultHoldings
                        (failing how (Just 1) . stamped clock)
                        $ \world -> do
                            (code, out, _) <-
                                runTreeWaiting
                                    (fakeWaiting clock)
                                    world
                                    ( sendLine
                                        world
                                        [recipientText (ask payee 5000000 [])]
                                        ["--yes"]
                                    )
                            ids <- submissions world
                            length ids `shouldBe` 1
                            lines out `shouldBe` map hexOf ids
                            inclusionReadsAfterSend (worldFake world)
                                `shouldReturn` 2
                            code `shouldBe` ExitSuccess

{- | What the clock, the sleeps and the reads after the first submission
say of a wait that ran out of its one second: a pause of 0.5 seconds after
every read that did not show the transaction, whatever that read did, the
reads at 0 and at 0.5 seconds and none at or after the deadline, and the
run stopped at the deadline: not before, not a pause later. A pause of
0.25 seconds, a gap of 0.6 seconds, a stop at 1.2 seconds or an early stop
is each another list or another number.
-}
waitWasBounded :: FakeClock -> Fake -> Expectation
waitWasBounded clock fake = do
    submitted <- fakeSubmitTimes fake
    reads' <- fakeReadTimes fake
    sleeps <- fakeSleeps clock
    ended <- fakeClockNow clock
    case submitted of
        [] -> expectationFailure "nothing was submitted"
        first : _ -> do
            sleeps `shouldBe` [pause, pause]
            map (subtract first) reads' `shouldBe` [0, pause]
            (ended - first) `shouldBe` timeoutMicroseconds

{- | The wait is the same whether the chain does not show the transaction yet
or fails the read: the control is today's wait for a transaction that is
accepted and not seen, which the numbers above describe too.
-}
theWaitIsBounded :: Spec
theWaitIsBounded =
    describe "the wait for a transaction that is accepted and not seen"
        $ it
            "pauses 0.5 seconds after each read, reads at 0 and 0.5 seconds, and stops at the deadline of one second"
        $ do
            clock <- newFakeClock
            withScenarioOf [10000, 10000, 10000] (stamped clock) $ \s -> do
                fakeSetPlans (scFake s) [AcceptNeverLands]
                (code, _, _) <-
                    runSubmitWaiting
                        (fakeWaiting clock)
                        (scFake s)
                        (submitArgs s <> timeoutArguments)
                code `shouldBe` ExitFailure 13
                waitWasBounded clock (scFake s)

{- | One deadline holds for the whole wait. A read that begins before it and
is answered after it, because the time passed while the read was under
way, does not count: even if the answer shows the transaction, the run
stops with status 13 and the next transaction is not sent.
-}
theDeadlineIsKept :: Spec
theDeadlineIsKept =
    describe "the deadline of the wait"
        $ it
            "an answer that shows the transaction after the deadline passed while the read was under way is not accepted: status 13, the next transaction not sent"
        $ do
            clock <- newFakeClock
            let late f =
                    f
                        { fsBeforeAnswer = \n ->
                            when (n == 2) $
                                fakeAdvance clock (timeoutMicroseconds + 100000)
                        }
            withScenarioOf
                [10000, 10000, 10000]
                (late . stamped clock)
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 1))
                    (code, out, _) <-
                        runSubmitWaiting
                            (fakeWaiting clock)
                            (scFake s)
                            (submitArgs s <> timeoutArguments)
                    sentIds (scFake s) `shouldReturn` take 1 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["sent-unknown", "not-sent", "not-sent"]
                    code `shouldBe` ExitFailure 13

{- | A read that failed, then one that showed nothing yet, then the deadline:
the message names the failed read as the last that failed, and does not say
that the last read failed, for it did not.
-}
theFailureIsNotTheLastRead :: Spec
theFailureIsNotTheLastRead =
    describe "a failed read followed by a read that shows nothing yet"
        $ it
            "ends with status 13 naming the failed read as the last that failed, not as the last read"
        $ do
            clock <- newFakeClock
            withScenarioOf
                [10000, 10000, 10000]
                (failing ReadRefused (Just 1) . stamped clock)
                $ \s -> do
                    fakeSetPlans (scFake s) [AcceptNeverLands]
                    (code, _, err) <-
                        runSubmitWaiting
                            (fakeWaiting clock)
                            (scFake s)
                            (submitArgs s <> timeoutArguments)
                    let told = messageOf err
                    told `shouldSatisfy` namesLastFailedRead 1
                    told `shouldNotSatisfy` isInfixOf "the last read of the chain failed"
                    inclusionReadsAfterSend (scFake s) `shouldReturn` 2
                    code `shouldBe` ExitFailure 13

{- | The message of a stop with status 13 on standard error: the
transaction, that it was accepted, the last failure and not only the
first, and the advice as a sentence that does not say the reverse.
-}
messageNamesWhatWasAccepted
    :: Advice -> String -> String -> Int -> Expectation
messageNamesWhatWasAccepted advice identity err failed = do
    let told = messageOf err
    failed `shouldSatisfy` (>= 2)
    told `shouldSatisfy` isInfixOf identity
    told `shouldSatisfy` isInfixOf "was accepted"
    -- it is the last failed read, and is said to be nothing more
    told `shouldSatisfy` namesLastFailedRead failed
    told `shouldNotSatisfy` isInfixOf "the last read of the chain failed"
    -- the advice is the whole sentence the command prints, at the end of the
    -- message: a prefix such as "do not", or any other wording, is not it
    told
        `shouldSatisfy` isSuffixOf
            ("; it is not sent again in this run; " <> adviceSentence advice)
    case advice of
        RunSubmit -> pure ()
        -- send writes no bundle and has no command to run on one
        CheckOnTheChain -> do
            told `shouldNotSatisfy` isInfixOf "submit"
            told `shouldNotSatisfy` isInfixOf "bundle"

{- | The message says "the last failed read of the chain" and, after it, what
the failed read of this number said, however the provider words it.
-}
namesLastFailedRead :: Int -> String -> Bool
namesLastFailedRead number told =
    any
        (isInfixOf (T.unpack (readFailureReason number)))
        [ drop (length marker) rest
        | rest <- tails told
        , marker `isPrefixOf` rest
        ]
  where
    marker = "the last failed read of the chain: "

{- | The line of standard error that stops the run for a transaction accepted
and not seen: the lines before it name files and amounts, not the stop.
-}
messageOf :: String -> String
messageOf err =
    filter
        (/= '`')
        (unwords (filter (isInfixOf "was accepted") (lines err)))

-- | What a message of status 13 tells its reader to do.
data Advice = RunSubmit | CheckOnTheChain

-- | The sentence each command ends the message of status 13 with.
adviceSentence :: Advice -> String
adviceSentence = \case
    RunSubmit ->
        "to check it, run submit on the bundle again: it finds the transaction if it has landed, and otherwise submits the same transaction again, which cannot pay twice"
    CheckOnTheChain ->
        "check it on the chain before sending the payment again: sending it again may pay twice"

submitReportsWhatWasAccepted :: Spec
submitReportsWhatWasAccepted =
    describe "submit, when every read fails until the time runs out" $
        forM_ failures $ \(name, how) ->
            it
                ( "reads that "
                    <> name
                    <> " end the run at the deadline with status 13, accepted and not seen, naming the last failure and how to check"
                )
                $ do
                    clock <- newFakeClock
                    withScenarioOf
                        [10000, 10000, 10000]
                        (failing how Nothing . stamped clock)
                        $ \s -> do
                            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                            (code, out, err) <-
                                runSubmitWaiting
                                    (fakeWaiting clock)
                                    (scFake s)
                                    (submitArgs s <> timeoutArguments)
                            waitWasBounded clock (scFake s)
                            failed <- inclusionReadsAfterSend (scFake s)
                            forM_ (take 1 (scTxs s)) $ \tx ->
                                messageNamesWhatWasAccepted
                                    RunSubmit
                                    (T.unpack (idText tx))
                                    err
                                    failed
                            sentIds (scFake s)
                                `shouldReturn` take 1 (idsOf (scTxs s))
                            receipt <- receiptOf out
                            map snd (outcomesOf receipt)
                                `shouldBe` ["sent-unknown", "not-sent", "not-sent"]
                            code `shouldBe` ExitFailure 13

sendReportsWhatWasAccepted :: Spec
sendReportsWhatWasAccepted =
    describe "send, when every read fails until the time runs out"
        $ it
            "ends at the deadline with status 13, accepted and not seen, naming the last failure and how to check"
        $ do
            clock <- newFakeClock
            withWorld
                defaultHoldings
                (failing ReadRefused Nothing . stamped clock)
                $ \world -> do
                    (code, out, err) <-
                        runTreeWaiting
                            (fakeWaiting clock)
                            world
                            ( sendLine
                                world
                                [recipientText (ask payee 5000000 [])]
                                ("--yes" : timeoutArguments)
                            )
                    ids <- submissions world
                    length ids `shouldBe` 1
                    waitWasBounded clock (worldFake world)
                    failed <- inclusionReadsAfterSend (worldFake world)
                    forM_ ids $ \identity ->
                        messageNamesWhatWasAccepted
                            CheckOnTheChain
                            (hexOf identity)
                            err
                            failed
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
            -- status 15 is told whole: what it is, then what each command's
            -- user does
            said 15
                `shouldBe` [ "send or submit stopped partway: "
                                <> notKnown
                                <> ", so the outcome of the transaction is not known; for submit, run it on the bundle again; for send to the chain, check the transaction named in the receipt on the chain before sending the payment again"
                           ]
            said 13 `shouldNotSatisfy` any (isInfixOf "first failed read")
        forM_ pageAdvice $ \(command, advice) ->
            it ("the page of " <> command <> " says what 13 and 15 cover") $ do
                run <- viaCwt [command, "--help"] ""
                runExit run `shouldBe` ExitSuccess
                let page = unwords (lines (runOut run))
                page
                    `shouldSatisfy` isInfixOf
                        ("status 13: " <> accepted <> ", and " <> readAgain)
                -- the whole sentence of 15, to the end of the option's text
                page
                    `shouldSatisfy` isInfixOf
                        ("status 15: " <> notKnown <> ", so " <> advice <> " (default: 600)")
        it
            "an answer that is not known, from send, does not tell the user to run submit"
            $ withWorld
                defaultHoldings
                (\f -> f{fsPlans = [Unknown "no answer" False]})
            $ \world -> do
                (code, _, err) <-
                    runTree
                        world
                        (sendLine world [recipientText (ask payee 5000000 [])] ["--yes"])
                code `shouldBe` ExitFailure 15
                err `shouldSatisfy` isInfixOf "is not known"
                err `shouldNotSatisfy` isInfixOf "submit"
  where
    pageAdvice =
        [
            ( "send"
            , "check the transaction named in the receipt on the chain before sending the payment again"
            )
        , ("submit", "run submit on the bundle again")
        ]
    accepted = "the transaction was accepted and not seen on the chain in time"
    readAgain =
        "a failed read of the chain is tried again until --confirm-timeout runs out"
    notKnown = "the answer to the submission itself failed or was not understood"
