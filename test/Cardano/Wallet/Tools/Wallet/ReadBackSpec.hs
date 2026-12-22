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
only those, so the reads before the send still succeed.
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
            submitReportsWhatWasAccepted
            sendRetriesAFailedRead
            sendReportsWhatWasAccepted
            statusesAreDocumented

-- | The ways a read fails, with how each is told.
failures :: [(String, ReadFailure)]
failures = [("refuses", ReadRefused), ("throws", ReadThrows)]

-- | A chain whose reads after the first submission fail this way, this often.
failing :: ReadFailure -> Maybe Int -> FakeSetup -> FakeSetup
failing how limit f =
    f{fsInclusionFault = Just (InclusionFailsAfterSend how limit)}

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
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
                    -- the failed read happened, and was followed by another
                    inclusionReadsAfterSend (scFake s) `shouldReturn` 4

submitReportsWhatWasAccepted :: Spec
submitReportsWhatWasAccepted =
    describe "submit, when every read fails until the time runs out" $
        forM_ failures $ \(name, how) ->
            it
                ( "reads that "
                    <> name
                    <> " end the run at the timeout with status 13, accepted and not seen, naming the failure and how to check"
                )
                $ withScenarioOf [10000, 10000, 10000] (failing how Nothing)
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    started <- getMonotonicTime
                    (code, out, err) <-
                        runSubmitArgs
                            (scFake s)
                            (submitArgs s <> ["--confirm-timeout", "1"])
                    ended <- getMonotonicTime
                    code `shouldBe` ExitFailure 13
                    -- not before the timeout, and not long after it
                    (ended - started) `shouldSatisfy` (>= 1)
                    (ended - started) `shouldSatisfy` (< 2.5)
                    sentIds (scFake s) `shouldReturn` take 1 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["sent-unknown", "not-sent", "not-sent"]
                    let told = unwords (lines err)
                    told `shouldSatisfy` \t -> all ((`isInfixOf` t) . T.unpack . idText) (take 1 (scTxs s))
                    told `shouldSatisfy` isInfixOf "was accepted"
                    told `shouldSatisfy` isInfixOf (T.unpack readFailureReason)
                    told `shouldSatisfy` isInfixOf "submit"
                    told `shouldSatisfy` isInfixOf "again"
                    -- retries are spaced, they are not a busy loop
                    reads' <- inclusionReadsAfterSend (scFake s)
                    reads' `shouldSatisfy` (\n -> n >= 2 && n <= 3)

sendRetriesAFailedRead :: Spec
sendRetriesAFailedRead =
    describe "send" $
        forM_ failures $ \(name, how) ->
            it
                ( "a read that "
                    <> name
                    <> " once after the provider accepted is tried again and the payment is confirmed"
                )
                $ withWorld defaultHoldings (failing how (Just 1))
                $ \world -> do
                    (code, out, _) <-
                        runTree
                            world
                            (sendLine world [recipientText (ask payee 5000000 [])] ["--yes"])
                    code `shouldBe` ExitSuccess
                    ids <- submissions world
                    length ids `shouldBe` 1
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` ["confirmed"]
                    inclusionReadsAfterSend (worldFake world) `shouldReturn` 2

sendReportsWhatWasAccepted :: Spec
sendReportsWhatWasAccepted =
    describe "send, when every read fails until the time runs out"
        $ it
            "ends at the timeout with status 13, accepted and not seen, naming the failure and how to check"
        $ withWorld defaultHoldings (failing ReadRefused Nothing)
        $ \world -> do
            started <- getMonotonicTime
            (code, out, err) <-
                runTree
                    world
                    ( sendLine
                        world
                        [recipientText (ask payee 5000000 [])]
                        ["--yes", "--confirm-timeout", "1"]
                    )
            ended <- getMonotonicTime
            code `shouldBe` ExitFailure 13
            (ended - started) `shouldSatisfy` (>= 1)
            (ended - started) `shouldSatisfy` (< 2.5)
            ids <- submissions world
            length ids `shouldBe` 1
            receipt <- receiptOf out
            map snd (outcomesOf receipt) `shouldBe` ["sent-unknown"]
            let told = unwords (lines err)
            told `shouldSatisfy` \t -> all ((`isInfixOf` t) . hexOf) (take 1 ids)
            told `shouldSatisfy` isInfixOf "was accepted"
            told `shouldSatisfy` isInfixOf (T.unpack readFailureReason)
            told `shouldSatisfy` isInfixOf "submit"

{- | What 13 and 15 cover is said by the table of statuses and by the pages
of both commands, and the table says it for @send@ too.
-}
statusesAreDocumented :: Spec
statusesAreDocumented =
    describe "the statuses 13 and 15" $ do
        it
            "the table says a failed read is tried again, for send and for submit"
            $ do
                let said n = [m | (k, m) <- exitStatuses, k == n]
                forM_ [13, 15 :: Int] $ \n ->
                    forM_ (said n) $ \m -> do
                        m `shouldSatisfy` isInfixOf "send"
                        m `shouldSatisfy` isInfixOf "submit"
                said 13 `shouldSatisfy` all (isInfixOf "read")
                said 15 `shouldSatisfy` all (isInfixOf "answer to the submission")
                length (said 13) `shouldBe` 1
                length (said 15) `shouldBe` 1
        forM_ ["send", "submit"] $ \command ->
            it ("the page of " <> command <> " says what 13 and 15 cover") $ do
                run <- viaCwt [command, "--help"] ""
                runExit run `shouldBe` ExitSuccess
                let page = unwords (lines (runOut run))
                forM_
                    [ "status 13: the transaction was accepted and not seen"
                    , "status 15: the answer to the submission"
                    ]
                    $ \said -> page `shouldSatisfy` isInfixOf said
