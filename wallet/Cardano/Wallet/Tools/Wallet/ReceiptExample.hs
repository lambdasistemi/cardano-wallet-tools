{- |
Module      : Cardano.Wallet.Tools.Wallet.ReceiptExample
Description : A receipt of a run, to show in the documentation
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

One receipt, of a run that sent the first transaction of a bundle and
found the second already on the chain. The documentation shows it twice,
as the summary and as the JSON, both rendered from this value by the
program's own renderers, so that what the page shows is what the program
prints.
-}
module Cardano.Wallet.Tools.Wallet.ReceiptExample
    ( receiptExample
    ) where

import Cardano.Wallet.Tools.Wallet.Receipt
    ( Entry (..)
    , How (..)
    , Outcome (..)
    , Point (..)
    , Receipt (..)
    )
import Data.ByteString qualified as BS

-- | A run that sent one transaction and found the other on the chain.
receiptExample :: Receipt
receiptExample =
    Receipt
        { receiptBundleHash = BS.replicate 32 0x5b
        , receiptOutcome = "success"
        , receiptReason = Nothing
        , receiptEntries =
            [ Entry
                { entryIdentity = BS.replicate 32 0xa1
                , entryOutcome =
                    Confirmed Sent (Just (Point 1234567 (BS.replicate 32 0xc3) 1))
                , entryClaims = ["pays 10 ada to the treasury"]
                }
            , Entry
                { entryIdentity = BS.replicate 32 0xb2
                , entryOutcome =
                    Confirmed Found (Just (Point 1234569 (BS.replicate 32 0xd4) 3))
                , entryClaims = ["pays 5 ada to the vault"]
                }
            ]
        }
