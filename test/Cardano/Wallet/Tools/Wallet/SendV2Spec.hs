{-# LANGUAGE LambdaCase #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.SendV2Spec
Description : send writes a bundle v2 when the chain serves the producers
License     : Apache-2.0

The wallet's outputs are the outputs of real transactions, which the fake
chain serves whole through the transactions read. @send --bundle@ then
writes version 2 carrying every transaction that produced an input of
the payment; when the chain cannot serve one of them it writes version
1 and says why in one line on standard error. The live proof is the
devnet acceptance; this spec holds the same promise offline.
-}
module Cardano.Wallet.Tools.Wallet.SendV2Spec (spec) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (serialiseAddr)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (inputsTxBodyL)
import Cardano.Ledger.Hashes (extractHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , Producer (..)
    , bundleRefusals
    , decodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    )
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.Char (isControl)
import Data.Foldable (toList)
import Data.List (isInfixOf, sort)
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Chain
import Support.Ledger (ConwayTx, hexOf, identityOf, outputsOfBodies)
import Support.Payment
    ( maryValue
    , payee
    , renderAddress
    , walletAddress
    , walletOutput
    )
import Support.Resolution (produces)
import Support.Send
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendV2: the producers of the inputs"
        $ do
            written
            fallsBack
            fallsBackOneLine

-- | Two transactions that paid the wallet one output each.
producers :: [ConwayTx]
producers =
    [ produces 51 [walletOutput (maryValue 100_000_000 [])]
    , produces 52 [walletOutput (maryValue 50_000_000 [])]
    ]

-- | The wallet holds what the producers paid, and the chain serves them.
chainOf' :: [ConwayTx] -> FakeSetup -> FakeSetup
chainOf' served setupped =
    setupped
        { fsAddressOutputs =
            [(serialiseAddr walletAddress, outputsOfBodies producers)]
        , fsTransactions = served
        }

-- | More than either output holds, so that both are spent.
wanted :: Ask
wanted = ask payee 120_000_000 []

bundleArgs :: World -> FilePath -> [String]
bundleArgs _ file =
    ["send", "--to", recipientText wanted]
        <> ["--bundle", file, "--from", T.unpack (renderAddress walletAddress)]
        <> providerArguments
        <> ["--yes"]

-- | The identities of the transactions the body of the first spends from.
spentFrom :: Bundle -> [BS.ByteString]
spentFrom bundle =
    sort . Set.toList . Set.fromList $
        [ hashToBytes (extractHash txid)
        | transaction <- toList (bundleTransactions bundle)
        , Right tx <- [decodeTransactionEnvelope (bundleTxEnvelope transaction)]
        , TxIn (TxId txid) _ <- toList (tx ^. bodyTxL . inputsTxBodyL)
        ]

written :: Spec
written =
    describe "when the chain serves the producers" $ do
        it
            "writes version 2, carrying the producer of every input and no more"
            $ withWorld defaultHoldings (chainOf' producers)
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, _, err) <- runTree world (bundleArgs world file)
                (code, err) `shouldBe` (ExitSuccess, err)
                bundle <-
                    BS.readFile file >>= either (fail . show) pure . decodeBundle
                case bundleProducers bundle of
                    Nothing -> expectationFailure "the bundle is version 1"
                    Just carried -> do
                        length carried `shouldBe` 2
                        sort (map producerIdentity carried)
                            `shouldBe` spentFrom bundle
                        sort (map producerIdentity carried)
                            `shouldBe` sort (map identityOf producers)
                bundleRefusals bundle `shouldBe` []
                err `shouldSatisfy` (not . isInfixOf "version 1")
        it
            "the bundle is read by bundle check and signed by sign, the producers carried and not signed"
            $ withWorld defaultHoldings (chainOf' producers)
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                    witnesses = worldDirectory world </> "witnesses"
                _ <- runTree world (bundleArgs world file)
                onDisk <-
                    BS.readFile file >>= either (fail . show) pure . decodeBundle
                bundleProducers onDisk `shouldSatisfy` maybe False (not . null)
                (checked, _, checkErr) <- runTree world ["bundle", "check", file]
                (checked, checkErr) `shouldBe` (ExitSuccess, checkErr)
                (signed, _, signErr) <-
                    runTree
                        world
                        [ "sign"
                        , file
                        , "--signing-key"
                        , worldKeyFile world
                        , "--out"
                        , witnesses
                        ]
                (signed, signErr) `shouldBe` (ExitSuccess, signErr)
                length <$> listDirectory witnesses `shouldReturn` 1

fallsBack :: Spec
fallsBack =
    describe "when the chain cannot serve every producer" $ do
        it
            "writes version 1 and says why in one line on standard error: nothing served"
            $ withWorld defaultHoldings id
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, _, err) <- runTree world (bundleArgs world file)
                (code, err) `shouldBe` (ExitSuccess, err)
                bundle <-
                    BS.readFile file >>= either (fail . show) pure . decodeBundle
                bundleProducers bundle `shouldBe` Nothing
                let said = [l | l <- lines err, "producers" `isInfixOf` l]
                said `shouldSatisfy` onlyMentioning (T.unpack unservedReason)
        it "writes version 1 and says why when one of two is missing" $
            withWorld defaultHoldings (chainOf' (take 1 producers)) $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, _, err) <- runTree world (bundleArgs world file)
                (code, err) `shouldBe` (ExitSuccess, err)
                bundle <-
                    BS.readFile file >>= either (fail . show) pure . decodeBundle
                bundleProducers bundle `shouldBe` Nothing
                let said = [l | l <- lines err, "producers" `isInfixOf` l]
                said
                    `shouldSatisfy` onlyMentioning (hexOf (identityOf (producers !! 1)))

fallsBackOneLine :: Spec
fallsBackOneLine =
    describe "when the provider fails with a message of several lines"
        $ it "says why in one line, whatever the message holds"
        $ withWorld
            defaultHoldings
            ( \s ->
                (chainOf' producers s)
                    { fsTransactionsThrow =
                        Just "first line\nsecond line\r\n\tthird\ESC[0m line"
                    }
            )
        $ \world -> do
            let file = worldDirectory world </> "send.bundle.json"
            (code, _, err) <- runTree world (bundleArgs world file)
            (code, err) `shouldBe` (ExitSuccess, err)
            bundle <-
                BS.readFile file >>= either (fail . show) pure . decodeBundle
            bundleProducers bundle `shouldBe` Nothing
            let said = [l | l <- lines err, "producers" `isInfixOf` l]
            said `shouldSatisfy` onlyMentioning "first line second line third"
            forM_ (lines err) $ \l ->
                l `shouldSatisfy` (not . any isControl)
            err `shouldSatisfy` (not . isInfixOf "\ESC")

-- | Exactly one line, and it carries the text.
onlyMentioning :: String -> [String] -> Bool
onlyMentioning needle = \case
    [line] -> needle `isInfixOf` line
    _ -> False
