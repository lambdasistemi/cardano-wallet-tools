{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitChecksSpec
Description : Every check of @submit@ comes before the first send
License     : Apache-2.0

A bundle of three chained transactions, each witnessed by the key its
input pays, is submitted to a fake chain that counts what it is sent. In
every row below exactly one thing is wrong with the last transaction or
with the witnesses, the first two are sound, and the command refuses
with status 10 naming what is wrong before the chain has been sent a
single transaction.
-}
module Cardano.Wallet.Tools.Wallet.SubmitChecksSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , encodeBundle
    )
import Cardano.Wallet.Tools.Sign (DetachedWitness (..))
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Data.List.NonEmpty qualified as NE
import Support.Chain
import Support.Ledger
import Support.Offline (headOf)
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitChecks: every check before the first send"
        $ do
            it "the sound bundle of the table is sent in full (the control)" $
                withScenario $ \s -> do
                    fakeSetPlans' s (replicate 3 (Accept 0))
                    (code, _, err) <- runSubmit s
                    -- standard error holds the witness files used and nothing else
                    (code, err)
                        `shouldBe` ( ExitSuccess
                                   , unlines
                                        [ "cwt: witness file: "
                                            <> (scWitnessDir s </> fst (witnessFor fixedKey tx))
                                        | tx <- scTxs s
                                        ]
                                   )
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
            namedRefusal
                "a named witness file that verifies against no transaction"
                ( \s -> do
                    let stray = witnessOverMessage fixedKey "no transaction signs this"
                    writeWitnessFiles (scDir s) [("stray.witness", stray)]
                    pure (scDir s </> "stray.witness", hexOf (detachedWitnessVKey stray))
                )
            refusal
                "a missing witness for the last transaction"
                ( \s -> do
                    let lastTx = last (scTxs s)
                    removeFile (scWitnessDir s </> fst (witnessFor fixedKey lastTx))
                    pure (hexOf (identityOf lastTx))
                )
            namedRefusal
                "a named witness file for a key no transaction needs"
                ( \s -> do
                    writeWitnessFiles
                        (scDir s)
                        [("stranger.witness", witnessOver strangerKey (headOf (scTxs s)))]
                    pure
                        ( scDir s </> "stranger.witness"
                        , hexOf (keyHashBytes strangerKey)
                        )
                )
            refusal
                "a witness of the needed key given twice"
                ( \s -> do
                    writeWitnessFiles
                        (scWitnessDir s)
                        [("again.witness", witnessOver fixedKey (headOf (scTxs s)))]
                    pure (hexOf (keyHashBytes fixedKey))
                )
            describe "expiry and funding are the chain's, set per row" $ do
                it "the last transaction's bound is named with the tip" $
                    withScenarioOf [10000, 10000, 50] id $ \s -> do
                        (code, _, err) <- runSubmit s
                        code `shouldBe` ExitFailure 10
                        err `shouldSatisfy` isInfixOf "50"
                        err `shouldSatisfy` isInfixOf "100"
                        sentIds (scFake s) `shouldReturn` []
                it "a chain that holds no funding refuses naming the input" $
                    withScenarioOf [10000, 10000, 10000] (\f -> f{fsOutputs = []}) $
                        \s -> do
                            (code, _, err) <- runSubmit s
                            code `shouldBe` ExitFailure 10
                            err `shouldSatisfy` isInfixOf (txInHex (funding 1))
                            sentIds (scFake s) `shouldReturn` []
            it "a bundle that fails its own checks is refused naming the check" $
                withScenario $ \s -> do
                    let bundle = bundleOf (scTxs s)
                        txs = NE.toList (bundleTransactions bundle)
                        broken =
                            init txs
                                <> [ (last txs)
                                        { bundleTxIdentity =
                                            flippedIdentity (bundleTxIdentity (last txs))
                                        }
                                   ]
                    BS.writeFile
                        (scBundle s)
                        (encodeBundle bundle{bundleTransactions = NE.fromList broken})
                    (code, _, err) <- runSubmit s
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf "identity"
                    sentIds (scFake s) `shouldReturn` []
            it "a witness path that cannot be read is refused naming it" $
                withScenario $ \s -> do
                    let missing = scDir s </> "no-such-witnesses"
                    (code, _, err) <-
                        runSubmitArgs
                            (scFake s)
                            (replace (scWitnessDir s) missing (submitArgs s))
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf missing
                    sentIds (scFake s) `shouldReturn` []
            it "a bundle file that cannot be read is refused naming it" $
                withScenario $ \s -> do
                    let missing = scDir s </> "no-such-bundle.json"
                    (code, _, err) <-
                        runSubmitArgs
                            (scFake s)
                            (replace (scBundle s) missing (submitArgs s))
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf missing
                    sentIds (scFake s) `shouldReturn` []
  where
    replace from to = map (\w -> if w == from then to else w)
    fakeSetPlans' s = fakeSetPlans (scFake s)
    -- one row: a witness file named on its own, besides the folder that
    -- holds the needed witnesses; the refusal names what it carries
    namedRefusal label breakIt =
        it ("refuses " <> label <> " before anything is sent") $
            withScenarioOf [10000, 10000, 10000] id $ \s -> do
                (file, named) <- breakIt s
                (code, _, err) <-
                    runSubmitArgs
                        (scFake s)
                        (submitArgs s <> ["--witnesses", file])
                code `shouldBe` ExitFailure 10
                err `shouldSatisfy` isInfixOf named
                sentIds (scFake s) `shouldReturn` []
    -- one row: break the scenario, learn what the refusal must name, run
    refusal label breakIt =
        it ("refuses " <> label <> " before anything is sent") $
            withScenarioOf [10000, 10000, 10000] id $ \s -> do
                named <- breakIt s
                (code, _, err) <- runSubmit s
                code `shouldBe` ExitFailure 10
                err `shouldSatisfy` isInfixOf named
                sentIds (scFake s) `shouldReturn` []
