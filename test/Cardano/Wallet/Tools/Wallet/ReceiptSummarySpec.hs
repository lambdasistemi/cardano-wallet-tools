{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.ReceiptSummarySpec
Description : The summary of a receipt
License     : Apache-2.0

The summary is held line by line, and a reason that a provider wrote is
held to be one line a terminal can show.
-}
module Cardano.Wallet.Tools.Wallet.ReceiptSummarySpec (spec) where

import Cardano.Wallet.Tools.Wallet.Receipt (Receipt (..))
import Cardano.Wallet.Tools.Wallet.ReceiptSummary (renderSummary)
import Data.ByteString.Char8 qualified as BC
import Data.Char (isControl)
import Support.Receipts (allOutcomes)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.ReceiptSummary: the receipt of a run, told to a person"
        $ do
            it
                "the summary tells every kind of outcome, one line each, in the receipt's order"
                $ lines (BC.unpack (renderSummary allOutcomes))
                    `shouldBe` [ "outcome: success"
                               , "bundle: " <> concat (replicate 32 "5b")
                               , "transaction "
                                    <> concat (replicate 32 "a1")
                                    <> ": confirmed (sent) at slot 1234567, confirmations 1"
                               , "transaction "
                                    <> concat (replicate 32 "b2")
                                    <> ": confirmed (found) at slot 1234569, confirmations 3"
                               , "transaction " <> concat (replicate 32 "e5") <> ": sent-unknown"
                               , "transaction " <> concat (replicate 32 "f6") <> ": refused"
                               , "transaction " <> concat (replicate 32 "07") <> ": not-sent"
                               , "transaction " <> concat (replicate 32 "08") <> ": confirmed (found)"
                               ]
            it
                "a reason that holds line ends and terminal control sequences is one line of words a terminal can show"
                $ do
                    let shown =
                            BC.unpack . renderSummary $
                                allOutcomes
                                    { receiptOutcome = "ledger-refused"
                                    , receiptReason =
                                        Just "refused:\nline two\r\ESC[31mred\ESC[0m\tand  more"
                                    }
                    lines shown
                        `shouldSatisfy` elem "reason: refused: line two [31mred [0m and more"
                    length (lines shown) `shouldBe` 9
                    filter (\c -> isControl c && c /= '\n') shown `shouldBe` ""
