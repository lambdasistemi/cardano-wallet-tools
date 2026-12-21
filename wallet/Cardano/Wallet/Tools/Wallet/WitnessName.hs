{- |
Module      : Cardano.Wallet.Tools.Wallet.WitnessName
Description : The name of the witness file of a transaction
License     : Apache-2.0

@sign@ writes the witness of a transaction under this name and @submit@
looks for it under the same: the identity of the transaction in
hexadecimal, and @.witness@.
-}
module Cardano.Wallet.Tools.Wallet.WitnessName
    ( witnessFileName
    ) where

import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Data.ByteString (ByteString)

-- | The file name of the witness of the transaction with this identity.
witnessFileName :: ByteString -> FilePath
witnessFileName identity = hexText identity <> ".witness"
