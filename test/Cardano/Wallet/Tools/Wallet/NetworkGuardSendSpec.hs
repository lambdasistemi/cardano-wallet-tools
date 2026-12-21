{- |
Module      : Cardano.Wallet.Tools.Wallet.NetworkGuardSendSpec
Description : send does not write version 1 over a version 2 candidate refused for its network
License     : Apache-2.0

The chain serves the transactions that made the wallet's outputs, and
those transactions made them on the other network than the one the
settings name. The candidate version 2 bundle carries them, and the
shared checks refuse it for that. The version 1 fallback is for a
candidate the chain could not serve; a candidate refused for its network is
a refusal of the send.
-}
module Cardano.Wallet.Tools.Wallet.NetworkGuardSendSpec (spec) where

import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Tx (txIdTx)
import Cardano.Ledger.Api.Tx.Out (TxOut, mkBasicTxOut)
import Cardano.Ledger.BaseTypes (Network (..), TxIx (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..), decodeBundle)
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.Chain
import Support.Ledger (ConwayTx, outputsOfBodies)
import Support.Payment
    ( maryValue
    , payee
    , renderAddress
    , walletAddress
    , walletOutput
    )
import Support.Resolution (produces)
import Support.Send
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

-- | The wallet's own output, as a transaction made it on mainnet.
mainnetWalletOutput :: Integer -> TxOut ConwayEra
mainnetWalletOutput ada = case walletAddress of
    Addr _ credential stake ->
        mkBasicTxOut (Addr Mainnet credential stake) (maryValue ada [])
    other -> error ("not a key address: " <> show other)

-- | Two transactions that made one output each for the wallet.
producersOf' :: (Integer -> TxOut ConwayEra) -> [ConwayTx]
producersOf' make =
    [ produces 51 [make 100_000_000]
    , produces 52 [make 50_000_000]
    ]

{- | The provider lists the outputs of the producers under the wallet's own
address, as they were made on the network of the settings, and serves
the producers that made them on the other network: the producers are
what the candidate bundle resolves its inputs from.
-}
lyingChain :: FakeSetup -> FakeSetup
lyingChain setupped =
    setupped
        { fsAddressOutputs =
            [
                ( serialiseAddr walletAddress
                , [ (ref, walletOutput (maryValue ada []))
                  | ((ref, _), ada) <-
                        zip (outputsOfBodies served) [100_000_000, 50_000_000]
                  ]
                )
            ]
        , fsTransactions = served
        }
  where
    served = producersOf' mainnetWalletOutput

{- | As the lying chain, but the second output the provider lists is at an
index its producer has no output at: the candidate has one input that
resolves to an address of the other network and one that does not resolve.
-}
lyingAndBrokenChain :: FakeSetup -> FakeSetup
lyingAndBrokenChain setupped =
    setupped
        { fsAddressOutputs =
            [
                ( serialiseAddr walletAddress
                , [ (ref, walletOutput (maryValue ada []))
                  | ((ref, _), ada) <-
                        zip
                            (map past (outputsOfBodies served))
                            [100_000_000, 50_000_000]
                  ]
                )
            ]
        , fsTransactions = served
        }
  where
    served = producersOf' mainnetWalletOutput
    past (ref, out) = case ref of
        TxIn txid (TxIx 0) | txid == txIdTx (served !! 1) -> (TxIn txid (TxIx 1), out)
        _ -> (ref, out)

-- | The wallet holds what the producers made, and the chain serves them.
chainOf' :: [ConwayTx] -> FakeSetup -> FakeSetup
chainOf' served setupped =
    setupped
        { fsAddressOutputs =
            [(serialiseAddr walletAddress, outputsOfBodies served)]
        , fsTransactions = served
        }

-- | More than either output holds, so that both are spent.
wanted :: Ask
wanted = ask payee 120_000_000 []

bundleArgs :: FilePath -> [String]
bundleArgs file =
    ["send", "--to", recipientText wanted]
        <> ["--bundle", file, "--from", T.unpack (renderAddress walletAddress)]
        <> providerArguments
        <> ["--yes"]

spec :: Spec
spec = describe "network guard" $ do
    describe "send, a candidate refused for its network" $ do
        it
            "writes version 2 when the producers made the outputs on the network of the settings (the control)"
            $ withWorld
                defaultHoldings
                (chainOf' (producersOf' (\ada -> walletOutput (maryValue ada []))))
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, _, err) <- runTree world (bundleArgs file)
                (code, err) `shouldBe` (ExitSuccess, err)
                bundle <-
                    BS.readFile file >>= either (fail . show) pure . decodeBundle
                bundleProducers bundle `shouldSatisfy` maybe False (not . null)
        it
            "is refused, with the status of a refused send, and writes no bundle, not version 1 either"
            $ withWorld defaultHoldings lyingChain
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, out, err) <- runTree world (bundleArgs file)
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf "transaction-network:"
                err `shouldSatisfy` (not . isInfixOf "the bundle is version 1")
                doesPathExist file `shouldReturn` False
        it
            "is refused for the input that resolves to the other network though another input does not resolve, and is not written as version 1"
            $ withWorld defaultHoldings lyingAndBrokenChain
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, out, err) <- runTree world (bundleArgs file)
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf "transaction-network:"
                err `shouldSatisfy` (not . isInfixOf "the bundle is version 1")
                doesPathExist file `shouldReturn` False
