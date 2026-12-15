{- |
Module      : Cardano.Wallet.Tools.Wallet.SendPaymentSpec
Description : send pays ada and tokens from the wallet, and prints the transaction id
License     : Apache-2.0

A person with a wallet pays ada to an address, and ada with a native
token to two addresses, with one command. What lands on the chain is
what the library of the payment builds for the wallet's outputs read
from the chain and the parameters read from it; the command selects and
prices nothing of its own. The chain is read only through the chain
backend, the outputs of the wallet's address and the protocol
parameters, and the body that reaches the chain is witnessed by the
wallet's key, which the fake chain verifies.
-}
module Cardano.Wallet.Tools.Wallet.SendPaymentSpec (spec) where

import Cardano.Ledger.Api.Tx.Body (feeTxBodyL, outputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out
    ( addrTxOutL
    , coinTxOutL
    , getMinCoinTxOut
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Wallet.Tools.Ledger.Payment (Payment, paymentSummary)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Chain
import Support.Ledger (hexOf)
import Support.Payment
    ( payee
    , recipientAddresses
    , renderAddress
    , testParams
    , walletAddress
    )
import Support.Send
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendPayment: pay ada and tokens with one command"
        $ do
            adaToOneAddress
            adaAndTokenToTwoAddresses
            smallOutputsAreRaised
            theChainIsReadThroughTheBackend
            submitOutcomesKeepTheirStatuses

adaToOneAddress :: Spec
adaToOneAddress =
    describe "ada to one address" $ do
        it
            "puts the payment the library builds on the chain and prints its transaction id"
            $ withWorld defaultHoldings id
            $ \world -> do
                let asks = [ask payee 5000000 []]
                expected <- expectedBody (worldHoldings world) asks
                (code, out, _) <-
                    runTree world (sendLine world (map recipientText asks) ["--yes"])
                code `shouldBe` ExitSuccess
                sentTransactions world `shouldReturn` [expected]
                ids <- submissions world
                length ids `shouldBe` 1
                lines out `shouldBe` map hexOf ids
        it
            "sends what the payment says to the recipient and the rest back to the wallet"
            $ withWorld defaultHoldings id
            $ \world -> do
                let asks = [ask payee 5000000 []]
                _ <- runTree world (sendLine world (map recipientText asks) ["--yes"])
                [body] <- sentTransactions world
                let outputs = toList (body ^. outputsTxBodyL)
                    paid = [out | out <- outputs, out ^. addrTxOutL == payee]
                    returned = [out | out <- outputs, out ^. addrTxOutL == walletAddress]
                map (^. coinTxOutL) paid `shouldBe` [Coin 5000000]
                length returned `shouldBe` 1
                let Coin fee = body ^. feeTxBodyL
                fee `shouldSatisfy` (> 0)
        it
            "is the same transaction for the same wallet, recipients and parameters"
            $ do
                first <- bodiesOf [ask payee 5000000 []]
                second <- bodiesOf [ask payee 5000000 []]
                first `shouldBe` second
                length first `shouldBe` 1

bodiesOf :: [Ask] -> IO [()]
bodiesOf asks = withWorld defaultHoldings id $ \world -> do
    (code, _, _) <-
        runTree world (sendLine world (map recipientText asks) ["--yes"])
    code `shouldBe` ExitSuccess
    bodies <- sentTransactions world
    expected <- expectedBody (worldHoldings world) asks
    pure [() | body <- bodies, body == expected]

adaAndTokenToTwoAddresses :: Spec
adaAndTokenToTwoAddresses =
    describe "ada and a native token to two addresses" $ do
        it "sends each recipient its ada and tokens in one transaction" $
            withWorld defaultHoldings id $ \world -> do
                let asks =
                        [ ask payee 3000000 [((0, 0), 4)]
                        , ask (recipientAddresses !! 2) 2000000 []
                        ]
                expected <- expectedBody (worldHoldings world) asks
                (code, out, _) <-
                    runTree world (sendLine world (map recipientText asks) ["--yes"])
                code `shouldBe` ExitSuccess
                sentTransactions world `shouldReturn` [expected]
                ids <- submissions world
                lines out `shouldBe` map hexOf ids
                length ids `shouldBe` 1
        it
            "sends a token the wallet holds in a second output, with the tokens left over as change"
            $ withWorld defaultHoldings id
            $ \world -> do
                let asks =
                        [ ask payee 3000000 [((0, 0), 4)]
                        , ask (recipientAddresses !! 1) 3000000 [((1, 1), 7)]
                        ]
                expected <- expectedBody (worldHoldings world) asks
                (code, _, _) <-
                    runTree world (sendLine world (map recipientText asks) ["--yes"])
                code `shouldBe` ExitSuccess
                sentTransactions world `shouldReturn` [expected]
        it "spells ada with decimals or in lovelace and means the same" $ do
            let spelled text = withWorld defaultHoldings id $ \world -> do
                    (code, _, _) <-
                        runTree
                            world
                            ( sendLine
                                world
                                [T.unpack (renderAddress payee) <> " " <> text]
                                ["--yes"]
                            )
                    code `shouldBe` ExitSuccess
                    sentTransactions world
            decimals <- spelled "2.5 ada"
            lovelace <- spelled "2500000 lovelace"
            padded <- spelled "2.500000 ada"
            decimals `shouldBe` lovelace
            padded `shouldBe` lovelace
            length lovelace `shouldBe` 1

smallOutputsAreRaised :: Spec
smallOutputsAreRaised =
    describe "an output too small for its tokens"
        $ it
            "is raised to the ledger minimum, and the summary shows what was asked next to it"
        $ withWorld defaultHoldings id
        $ \world -> do
            let asks = [ask payee 100000 [((0, 0), 2)]]
            expectedPay <-
                either (fail . show) pure (expectedPayment (worldHoldings world) asks)
            (code, _, err) <-
                runTree world (sendLine world (map recipientText asks) ["--yes"])
            code `shouldBe` ExitSuccess
            [body] <- sentTransactions world
            let sent =
                    [ out | out <- toList (body ^. outputsTxBodyL), out ^. addrTxOutL == payee
                    ]
            case sent of
                [out] -> do
                    out ^. coinTxOutL `shouldSatisfy` (> Coin 100000)
                    out ^. coinTxOutL `shouldSatisfy` (>= getMinCoinTxOut testParams out)
                other ->
                    expectationFailure
                        ("not one output to the recipient: " <> show (length other))
            err
                `shouldSatisfy` isInfixOf
                    "requested 0.100000 ada, raised to the minimum the ledger requires"
            summaryOf expectedPay `shouldSatisfy` all (`isInfixOf` err)

theChainIsReadThroughTheBackend :: Spec
theChainIsReadThroughTheBackend =
    describe "reads of the chain"
        $ it
            "ask the backend once for the outputs of the wallet's address and once for the parameters"
        $ withWorld defaultHoldings id
        $ \world -> do
            (code, _, _) <-
                runTree
                    world
                    (sendLine world [recipientText (ask payee 5000000 [])] ["--yes"])
            code `shouldBe` ExitSuccess
            addressReads world `shouldReturn` [walletBytes]
            parameterReads world `shouldReturn` 1

submitOutcomesKeepTheirStatuses :: Spec
submitOutcomesKeepTheirStatuses =
    describe "what the chain says of the transaction" $ do
        it
            "a refusal by the ledger ends with status 11 and the receipt on standard output"
            $ withWorld
                defaultHoldings
                (\s -> s{fsPlans = [Reject "BadInputsUTxO"]})
            $ \world -> do
                (code, out, err) <-
                    runTree
                        world
                        (sendLine world [recipientText (ask payee 5000000 [])] ["--yes"])
                code `shouldBe` ExitFailure 11
                ids <- submissions world
                receipt <- receiptOf out
                outcomesOf receipt
                    `shouldBe` [(T.pack (hexOf i), "refused") | i <- ids]
                length ids `shouldBe` 1
                err `shouldSatisfy` isInfixOf "was refused by the ledger"
        it
            "an answer that does not say whether it was accepted ends with status 15 and the receipt"
            $ withWorld
                defaultHoldings
                (\s -> s{fsPlans = [Unknown "no answer" False]})
            $ \world -> do
                (code, out, _) <-
                    runTree
                        world
                        (sendLine world [recipientText (ask payee 5000000 [])] ["--yes"])
                code `shouldBe` ExitFailure 15
                receipt <- receiptOf out
                map snd (outcomesOf receipt) `shouldBe` ["sent-unknown"]
                sentIdsAfter <- submissions world
                length sentIdsAfter `shouldBe` 1

-- the lines a person reads before confirming, from the library
summaryOf :: Payment -> [String]
summaryOf = map T.unpack . paymentSummary
