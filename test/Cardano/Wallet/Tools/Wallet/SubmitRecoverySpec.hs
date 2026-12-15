{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitRecoverySpec
Description : Sending in order, confirming each, and recovering without sending twice
License     : Apache-2.0

A bundle of three chained transactions on a fake chain that logs every
call. The transactions are sent in the bundle's order, each one only
after the one before is seen on the chain; a rerun sends nothing the
chain holds; an answer that does not say whether a transaction was
accepted stops the run, the transaction is reported as sent with an
unknown outcome and is not sent again in that run; and each way a run
can end has its own exit status and its own receipt.
-}
module Cardano.Wallet.Tools.Wallet.SubmitRecoverySpec (spec) where

import Data.Aeson (Value (String))
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Support.Chain
import Support.Ledger (fixedKey, hexTextOf)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitRecovery: ordered, confirmed, never twice"
        $ do
            it
                "sends every transaction in the bundle's order and waits for each to be seen"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 1))
                    (code, out, _) <- runSubmit s
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
                    events <- fakeEvents (scFake s)
                    confirmedBeforeNext (idsOf (scTxs s)) events `shouldBe` True
                    -- the instrument can fail: the same log with the submissions moved together
                    confirmedBeforeNext
                        (idsOf (scTxs s))
                        (moveSubmissionsFirst events)
                        `shouldBe` False
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
                    map fst (outcomesOf receipt) `shouldBe` map idText (scTxs s)
            it "a rerun sends nothing the chain holds, and says it found them" $
                withScenario $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    _ <- runSubmit s
                    sentBefore <- sentIds (scFake s)
                    (code, out, _) <- runSubmit s
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s) `shouldReturn` sentBefore
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
                    [transactionField (idText tx) "how" receipt | tx <- scTxs s]
                        `shouldBe` replicate 3 (Just (String "found"))
            it "sends only what the chain does not hold" $
                withScenarioOf [10000, 10000, 10000] id $ \s -> do
                    let held = take 2 (idsOf (scTxs s))
                    -- the first two are on the chain from the start
                    withHeld s held $ \fake -> do
                        (code, _, _) <- runSubmitArgs fake (submitArgs s)
                        code `shouldBe` ExitSuccess
                        sentIds fake `shouldReturn` [idsOf (scTxs s) !! 2]
            it
                "an answer that does not say stops the run: partial, the transaction sent with an unknown outcome, the rest not sent"
                $ withScenario
                $ \s -> do
                    fakeSetPlans
                        (scFake s)
                        [Accept 0, Unknown "the relay did not answer" False]
                    (code, out, _) <- runSubmit s
                    code `shouldBe` ExitFailure 15
                    sentIds (scFake s) `shouldReturn` take 2 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["confirmed", "sent-unknown", "not-sent"]
            it
                "a rerun after that resumes with the transaction the chain does not hold, and the one after"
                $ withScenario
                $ \s -> do
                    fakeSetPlans
                        (scFake s)
                        [Accept 0, Unknown "the relay did not answer" False]
                    _ <- runSubmit s
                    fakeSetPlans (scFake s) [Accept 0, Accept 0]
                    (code, _, _) <- runSubmit s
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s)
                        `shouldReturn` ( take 2 (idsOf (scTxs s))
                                            <> drop 1 (idsOf (scTxs s))
                                       )
            it
                "an unknown answer for a transaction that landed anyway is not sent again by the rerun"
                $ withScenario
                $ \s -> do
                    fakeSetPlans
                        (scFake s)
                        [Accept 0, Unknown "the relay did not answer" True]
                    (first', _, _) <- runSubmit s
                    first' `shouldBe` ExitFailure 15
                    fakeSetPlans (scFake s) [Accept 0]
                    (code, _, _) <- runSubmit s
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s)
                        `shouldReturn` (take 2 (idsOf (scTxs s)) <> [idsOf (scTxs s) !! 2])
            it
                "a refusal by the ledger stops the run with status 11 and names the ledger's answer"
                $ withScenario
                $ \s -> do
                    fakeSetPlans
                        (scFake s)
                        [Accept 0, Reject "BadInputsUTxO the input is spent"]
                    (code, out, _) <- runSubmit s
                    code `shouldBe` ExitFailure 11
                    sentIds (scFake s) `shouldReturn` take 2 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["confirmed", "refused", "not-sent"]
                    show (transactionField (idText (scTxs s !! 1)) "ledgerAnswer" receipt)
                        `shouldSatisfy` isInfixOf "BadInputsUTxO"
            it
                "a transaction accepted and never seen ends the run with status 13, sent once, the rest not sent"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) [Accept 0, AcceptNeverLands]
                    (code, out, _) <-
                        runSubmitArgs (scFake s) (submitArgs s <> ["--confirm-timeout", "1"])
                    code `shouldBe` ExitFailure 13
                    sentIds (scFake s) `shouldReturn` take 2 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["confirmed", "sent-unknown", "not-sent"]
            it
                "a provider that cannot be read before the first send ends the run with status 12 and sends nothing"
                $ withScenarioOf
                    [10000, 10000, 10000]
                    (\f -> f{fsInclusionFault = Just InclusionUnavailable})
                $ \s -> do
                    (code, out, err) <- runSubmit s
                    code `shouldBe` ExitFailure 12
                    err `shouldSatisfy` isInfixOf "provider"
                    sentIds (scFake s) `shouldReturn` []
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "not-sent"
            it
                "an inclusion answer for fewer transactions than were asked about is the provider failing: nothing is sent"
                $ withScenarioOf
                    [10000, 10000, 10000]
                    (\f -> f{fsInclusionFault = Just InclusionShort})
                $ \s -> do
                    (code, _, _) <- runSubmit s
                    code `shouldBe` ExitFailure 12
                    sentIds (scFake s) `shouldReturn` []
  where
    _unused = hexTextOf

{- | Whether, in the log, each submission after the first comes after the
chain was seen to hold the one before.
-}
confirmedBeforeNext :: [ByteString] -> [Event] -> Bool
confirmedBeforeNext ids events = all ok (zip ids (drop 1 ids))
  where
    ok (earlier, next) =
        case ( position (EvSubmit next) events
             , lastSeen earlier events
             ) of
            (Just submitted, Just seen) -> seen < submitted
            _ -> False
    position e es = lookup e (zip es [0 :: Int ..])
    lastSeen identity es =
        case [ i
             | (EvInclusion asked, i) <- zip es [0 :: Int ..]
             , (identity, True) `elem` asked
             , i > fromMaybe 0 (position (EvSubmit identity) es)
             ] of
            [] -> Nothing
            seen -> Just (last seen)

-- | A log where every submission comes before every read.
moveSubmissionsFirst :: [Event] -> [Event]
moveSubmissionsFirst events =
    [e | e@(EvSubmit _) <- events] <> [e | e <- events, notSubmit e]
  where
    notSubmit (EvSubmit _) = False
    notSubmit _ = True

-- | The scenario's chain restarted with some transactions already on it.
withHeld :: Scenario -> [ByteString] -> (Fake -> IO a) -> IO a
withHeld s held action = do
    fake <-
        newFake
            setup
                { fsOutputs = fundedOutputs fixedKey (scTxs s)
                , fsHeld = held
                , fsPlans = [Accept 0]
                }
    action fake
