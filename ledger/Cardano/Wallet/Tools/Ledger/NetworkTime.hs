{- |
Module      : Cardano.Wallet.Tools.Ledger.NetworkTime
Description : A network's name and the time of its slots
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

What a network magic says without a node: which public network it is, and
when a slot of that network starts. The times rest on the slot lengths the
public networks have used: 20 seconds in the Byron era of mainnet and
Preprod and 1 second from the first Shelley slot on, 1 second from the
start on Preview. A change of slot length by the network would make them
wrong. A development network's start is not known offline, so its slots
have no time here. No clock is read.
-}
module Cardano.Wallet.Tools.Ledger.NetworkTime
    ( networkName
    , shortNetworkName
    , slotTime
    ) where

import Cardano.Ledger.BaseTypes (SlotNo (..))
import Cardano.Wallet.Tools.Ledger.Address (mainnetMagic)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
    ( UTCTime (..)
    , addUTCTime
    , fromGregorian
    , secondsToDiffTime
    )
import Data.Word (Word32)

-- | The name of the network a magic names.
networkName :: Word32 -> Text
networkName magic
    | magic == mainnetMagic = "Mainnet · real ADA"
    | magic == preprodMagic = "Preprod"
    | magic == previewMagic = "Preview"
    | otherwise =
        "Development network (magic " <> T.pack (show magic) <> ")"

-- | The network as a sentence names it: on Preprod, on a development network.
shortNetworkName :: Word32 -> Text
shortNetworkName magic
    | magic == mainnetMagic = "Mainnet"
    | magic == preprodMagic || magic == previewMagic = networkName magic
    | otherwise =
        "a development network (magic " <> T.pack (show magic) <> ")"

preprodMagic, previewMagic :: Word32
preprodMagic = 1
previewMagic = 2

{- | The start of a slot in UTC on a public network; nothing on any other,
whose start time is not known offline.
-}
slotTime :: Word32 -> SlotNo -> Maybe UTCTime
slotTime magic (SlotNo slot)
    | magic == mainnetMagic =
        Just (timeOf (at 2017 9 23 (21, 44, 51)) 4492800)
    | magic == preprodMagic = Just (timeOf (at 2022 6 1 (0, 0, 0)) 86400)
    | magic == previewMagic = Just (timeOf (at 2022 10 25 (0, 0, 0)) 0)
    | otherwise = Nothing
  where
    -- the chain's start, and the number of its slots of 20 seconds; in
    -- unbounded integers, so that no slot a body carries wraps round
    timeOf start byron =
        addUTCTime
            (fromInteger (20 * min n byron + max 0 (n - byron)))
            start
    n = toInteger slot
    at year month day (h, m, s) =
        UTCTime
            (fromGregorian year month day)
            (secondsToDiffTime (h * 3600 + m * 60 + s))
