{- |
Module      : Cardano.Wallet.Tools.Ledger.RequiredSigners
Description : The required signers of a transaction
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The key hashes a transaction's body lists as required signers, as the
28 bytes the ledger holds. Pure: no files, no clock, no network.
-}
module Cardano.Wallet.Tools.Ledger.RequiredSigners
    ( requiredSignerHashes
    , bodyRequiredSigners
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (reqSignerHashesTxBodyL)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, Tx)
import Cardano.Ledger.Keys (unKeyHash)
import Cardano.Wallet.Tools.Ledger.Envelope (decodeTransaction)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Set (Set)
import Data.Set qualified as Set
import Lens.Micro ((^.))

{- | The required signers of the complete Conway transaction these bytes
are, or why they are not one.
-}
requiredSignerHashes :: ByteString -> Either String (Set ByteString)
requiredSignerHashes = fmap bodyRequiredSigners . decodeTransaction

-- | The required signers of a decoded transaction.
bodyRequiredSigners :: Tx TopTx ConwayEra -> Set ByteString
bodyRequiredSigners tx =
    Set.fromList
        [ hashToBytes (unKeyHash hash)
        | hash <- toList (tx ^. bodyTxL . reqSignerHashesTxBodyL)
        ]
