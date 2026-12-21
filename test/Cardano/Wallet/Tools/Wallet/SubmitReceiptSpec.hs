{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitReceiptSpec
Description : The receipt says what was done, and of what
License     : Apache-2.0

The receipt is JSON on standard output, and the same bytes in the file
named by @--receipt@. It holds the hash of the exact bundle bytes, the
outcome of the run, and for each transaction its identity, what became of
it, and what the builder claims it does, as claims. The hash is taken
here by an independent library over the file as it is on disk.
-}
module Cardano.Wallet.Tools.Wallet.SubmitReceiptSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    )
import Cardano.Wallet.Tools.Wallet.Receipt (renderReceipt)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf)
import Data.Vector qualified as V
import Support.Chain
import Support.Ledger
import Support.Receipts
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitReceipt: the receipt"
        $ do
            it "holds the hash of the exact bytes of the bundle file" $
                withScenario $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (_, out, _) <- runSubmit s
                    receipt <- receiptOf out
                    receiptField "bundleHash" receipt
                        `shouldBe` Just (String (hexTextOf (blake2b256 (scBundleBytes s))))
            it
                "changes with one byte of the file, though the bundle it holds is the same"
                $ withScenario
                $ \s -> do
                    BS.appendFile (scBundle s) "\n"
                    bytes <- BS.readFile (scBundle s)
                    bytes `shouldNotBe` scBundleBytes s
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (_, out, _) <- runSubmit s
                    receipt <- receiptOf out
                    receiptField "bundleHash" receipt
                        `shouldBe` Just (String (hexTextOf (blake2b256 bytes)))
            it
                "names the outcome of the run and the chain point of each confirmed transaction"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (_, out, _) <- runSubmit s
                    receipt <- receiptOf out
                    receiptField "outcome" receipt `shouldBe` Just (String "success")
                    mapM_
                        ( \tx ->
                            show (transactionField (idText tx) "chainPoint" receipt)
                                `shouldSatisfy` (\shown -> "100" `isInfix` shown)
                        )
                        (scTxs s)
            it
                "shows what the builder says each transaction does as claims, never as facts"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (_, out, _) <- runSubmit s
                    receipt <- receiptOf out
                    let claimed =
                            [ (idText tx, bundleTxEffects t)
                            | (tx, t) <-
                                zip (scTxs s) (foldr (:) [] (bundleTransactions (bundleOf (scTxs s))))
                            ]
                    mapM_
                        ( \(identity, effects) ->
                            transactionField identity "claims" receipt
                                `shouldBe` Just (Array (fromList' (map String effects)))
                        )
                        claimed
                    out `shouldSatisfy` (not . ("effects" `isInfix`))
            it
                "prints, for a fixed run, the very bytes the base of this change printed"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 1))
                    (_, out, _) <- runSubmit s
                    golden <- threeChainedJson
                    BC.pack out `shouldBe` golden
            it
                "renders every kind of outcome as the base of this change rendered it"
                $ do
                    golden <- allOutcomesJson
                    renderReceipt allOutcomes `shouldBe` golden
            it "--receipt writes the same bytes to a new file" $
                withScenario $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    let path = scDir s </> "receipt.json"
                    (code, out, _) <-
                        runSubmitArgs (scFake s) (submitArgs s <> ["--receipt", path])
                    code `shouldBe` ExitSuccess
                    written <- BC.unpack <$> BS.readFile path
                    written `shouldBe` out
            it
                "--receipt naming a file that exists is refused before anything is sent, the file untouched"
                $ withScenario
                $ \s -> do
                    let path = scDir s </> "receipt.json"
                    BS.writeFile path "keep me"
                    (code, _, err) <-
                        runSubmitArgs (scFake s) (submitArgs s <> ["--receipt", path])
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfix path
                    sentIds (scFake s) `shouldReturn` []
                    BS.readFile path `shouldReturn` "keep me"
                    doesFileExist path `shouldReturn` True
  where
    isInfix needle haystack = needle `isInfixOf` haystack

    fromList' = V.fromList
