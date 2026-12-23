{- |
Module      : Cardano.Wallet.Tools.Ledger.Amount
Description : Amounts as a signer reads them
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

ADA to six decimals and raw quantities, both with their thousands
separated by commas. Exact: nothing is rounded. The unit is left to the
line that shows the amount.
-}
module Cardano.Wallet.Tools.Ledger.Amount
    ( adaText
    , signedAdaText
    , groupedText
    , signedText
    ) where

import Cardano.Ledger.Coin (Coin (..))
import Data.Text (Text)
import Data.Text qualified as T

-- | A number with a comma between its thousands.
groupedText :: Integer -> Text
groupedText n
    | n < 0 = "-" <> groupedText (negate n)
    | otherwise =
        T.reverse . T.intercalate "," . T.chunksOf 3 . T.reverse $
            T.pack (show n)

-- | A change of a raw quantity, with its sign.
signedText :: Integer -> Text
signedText n
    | n < 0 = groupedText n
    | otherwise = "+" <> groupedText n

-- | An amount of lovelace as ADA, to six decimals.
adaText :: Coin -> Text
adaText (Coin lovelace)
    | lovelace < 0 = "-" <> adaText (Coin (negate lovelace))
    | otherwise =
        groupedText whole <> "." <> T.justifyRight 6 '0' (T.pack (show part))
  where
    (whole, part) = lovelace `divMod` 1000000

-- | A change of lovelace as ADA, with its sign.
signedAdaText :: Integer -> Text
signedAdaText lovelace
    | lovelace < 0 = adaText (Coin lovelace)
    | otherwise = "+" <> adaText (Coin lovelace)
