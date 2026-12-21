{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Support.Receipts
Description : Receipts to render, and the bytes of the base that the JSON must keep
License     : Apache-2.0

The JSON receipt is what scripts and @ckeri wallet@ read, so its bytes
are held to files printed by the program as it was before the summary
existed (commit cd170b5), not to what the program prints now:

* @test\/fixtures\/receipt\/all-outcomes.json@: the renderer of the base
  (@Receipt.hs@ of cd170b5, compiled alone) over 'allOutcomes';
* @test\/fixtures\/receipt\/three-chained.json@: the standard output of
  @submit@ at cd170b5 behaviour (standard output not a terminal) over the
  scenario of three chained transactions on the fake chain, each accepted
  and seen at the first question.
-}
module Support.Receipts
    ( allOutcomes
    , allOutcomesJson
    , threeChainedJson
    ) where

import Cardano.Wallet.Tools.Wallet.Receipt
    ( Entry (..)
    , How (..)
    , Outcome (..)
    , Point (..)
    , Receipt (..)
    )
import Data.ByteString qualified as BS

-- | A receipt with every kind of outcome, confirmed with and without a point.
allOutcomes :: Receipt
allOutcomes =
    Receipt
        { receiptBundleHash = BS.replicate 32 0x5b
        , receiptOutcome = "success"
        , receiptReason = Nothing
        , receiptEntries =
            [ Entry
                (BS.replicate 32 0xa1)
                (Confirmed Sent (Just (Point 1234567 (BS.replicate 32 0xc3) 1)))
                ["pays 10 ada to the treasury"]
            , Entry
                (BS.replicate 32 0xb2)
                (Confirmed Found (Just (Point 1234569 (BS.replicate 32 0xd4) 3)))
                ["pays 5 ada to the vault"]
            , Entry (BS.replicate 32 0xe5) SentUnknown []
            , Entry (BS.replicate 32 0xf6) (Refused "BadInputsUTxO") ["x"]
            , Entry (BS.replicate 32 0x07) NotSent ["y"]
            , Entry (BS.replicate 32 0x08) (Confirmed Found Nothing) []
            ]
        }

-- | The bytes of the base for 'allOutcomes'.
allOutcomesJson :: IO BS.ByteString
allOutcomesJson = BS.readFile "test/fixtures/receipt/all-outcomes.json"

-- | The bytes of the base for the scenario of three chained transactions, each seen at once.
threeChainedJson :: IO BS.ByteString
threeChainedJson = BS.readFile "test/fixtures/receipt/three-chained.json"
