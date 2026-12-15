{- |
Module      : Cardano.Wallet.Tools.Wallet.SendRefusalsSpec
Description : what send refuses, with the status 27 and the shortfall named
License     : Apache-2.0

The refusals of @send@ itself, each with status 27 and named on standard
error with its shortfall where there is one: not enough ada, naming
what is missing including what the minimums and the fee added; not
enough of a token, naming it and the amount missing; a token the wallet
holds none of, which is said as that and not as a shortage. Nothing is
sent, nothing is printed on standard output. Status 27 is in the tree's
table of exit statuses, and the statuses of @submit@ are still there.
-}
module Cardano.Wallet.Tools.Wallet.SendRefusalsSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Payment (PaymentRefusal (..))
import Cardano.Wallet.Tools.Selection.Strategy (Shortfall (..))
import Cardano.Wallet.Tools.Wallet (exitStatuses)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Support.Chain
import Support.Payment (maryValue, payee)
import Support.Send
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendRefusals: status 27, named, nothing sent"
        $ do
            shortOfAda
            shortOfATokenAndUnknownToken
            theChainCannotBeRead
            theTableOfStatuses

refusedWith
    :: World -> [Ask] -> IO (String, String)
refusedWith world asks = do
    (code, out, err) <-
        runTree world (sendLine world (map recipientText asks) ["--yes"])
    code `shouldBe` ExitFailure 27
    out `shouldBe` ""
    submissions world `shouldReturn` []
    pure (out, err)

shortOfAda :: Spec
shortOfAda =
    describe "not enough ada" $ do
        it
            "names the ada that is missing, with the part the minimums and the fee added"
            $ withWorld [maryValue 4000000 []] id
            $ \world -> do
                let asks = [ask payee 5000000 []]
                shortfall <- case expectedPayment (worldHoldings world) asks of
                    Left (Insufficient s) -> pure s
                    other -> fail ("the library builds " <> show other)
                (_, err) <- refusedWith world asks
                shortfallAda shortfall `shouldSatisfy` (> 1000000)
                err `shouldSatisfy` isInfixOf (adaText (shortfallAda shortfall))
                shortfallAdded shortfall `shouldSatisfy` (> 0)
                err `shouldSatisfy` isInfixOf (adaText (shortfallAdded shortfall))
        it "a wallet with nothing in it is short of everything that was asked" $
            withWorld [] id $ \world -> do
                let asks = [ask payee 5000000 []]
                shortfall <- case expectedPayment [] asks of
                    Left (Insufficient s) -> pure s
                    other -> fail ("the library builds " <> show other)
                (_, err) <- refusedWith world asks
                err `shouldSatisfy` isInfixOf (adaText (shortfallAda shortfall))

shortOfATokenAndUnknownToken :: Spec
shortOfATokenAndUnknownToken =
    describe "tokens" $ do
        it
            "a token held in too small a quantity is named with the amount missing"
            $ withWorld defaultHoldings id
            $ \world -> do
                -- the wallet holds ten of the first token
                let asks = [ask payee 5000000 [((0, 0), 14)]]
                shortfall <- case expectedPayment (worldHoldings world) asks of
                    Left (Insufficient s) -> pure s
                    other -> fail ("the library builds " <> show other)
                Map.elems (shortfallTokens shortfall) `shouldBe` [4]
                (_, err) <- refusedWith world asks
                err `shouldSatisfy` isInfixOf (assetText (0, 0))
                err `shouldSatisfy` isInfixOf "short by 4 of"
        it
            "a token the wallet holds none of is unknown, which is not a shortage"
            $ withWorld defaultHoldings id
            $ \world -> do
                let asks = [ask payee 5000000 [((2, 0), 1)]]
                (_, err) <- refusedWith world asks
                err `shouldSatisfy` isInfixOf (assetText (2, 0))
                err `shouldSatisfy` isInfixOf "the wallet holds none of"
                err `shouldSatisfy` (not . isInfixOf "short by")
        it "a token both short and unknown names each as what it is" $
            withWorld defaultHoldings id $ \world -> do
                let asks =
                        [ ask payee 5000000 [((0, 0), 14), ((2, 0), 1)]
                        ]
                (_, err) <- refusedWith world asks
                err `shouldSatisfy` isInfixOf "short by 4 of"
                err `shouldSatisfy` isInfixOf "the wallet holds none of"

theChainCannotBeRead :: Spec
theChainCannotBeRead =
    describe "a chain that does not answer"
        $ it
            "no parameters means no payment is built, and the refusal says what could not be read"
        $ withWorld defaultHoldings (\s -> s{fsParameters = Nothing})
        $ \world -> do
            (_, err) <- refusedWith world [ask payee 5000000 []]
            err `shouldSatisfy` isInfixOf "protocol parameters"

theTableOfStatuses :: Spec
theTableOfStatuses =
    describe "the table of exit statuses" $ do
        it "lists 27, as the refusal of send" $
            [say | (27, say) <- exitStatuses]
                `shouldSatisfy` (\says -> length says == 1 && all (isInfixOf "send refused") says)
        it "keeps the statuses of submit as they were" $
            forM_ [10, 11, 12, 13, 15, 26] $ \n ->
                map fst exitStatuses `shouldSatisfy` elem n
