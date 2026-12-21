{- |
Module      : Cardano.Wallet.Tools.Wallet.ReceiptSummary
Description : What a person reads of a receipt at a terminal
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The summary of a receipt, one fact per line: how the run ended and why,
the hash of the bundle file the run sent, and for each transaction, in
the bundle's order, its identity and what became of it. It is computed
from the same 'Receipt' value as the JSON receipt, and names things as
the JSON does. It carries no claim of the builder and no answer of the
ledger: those are in the JSON.
-}
module Cardano.Wallet.Tools.Wallet.ReceiptSummary
    ( renderSummary
    ) where

import Cardano.Wallet.Tools.Wallet.Receipt
    ( Entry (..)
    , Outcome (..)
    , Point (..)
    , Receipt (..)
    , hex
    , howName
    , outcomeName
    )
import Data.ByteString (ByteString)
import Data.Char (isControl)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | The summary of a receipt: lines of text, each ended by a newline.
renderSummary :: Receipt -> ByteString
renderSummary = TE.encodeUtf8 . T.unlines . summaryLines

summaryLines :: Receipt -> [Text]
summaryLines receipt =
    ["outcome: " <> receiptOutcome receipt]
        <> [ "reason: " <> oneLine reason
           | Just reason <- [receiptReason receipt]
           ]
        <> ["bundle: " <> hex (receiptBundleHash receipt)]
        <> map entryLine (receiptEntries receipt)

entryLine :: Entry -> Text
entryLine entry =
    "transaction "
        <> hex (entryIdentity entry)
        <> ": "
        <> outcomeName (entryOutcome entry)
        <> case entryOutcome entry of
            Confirmed how point ->
                " (" <> howName how <> ")" <> maybe "" pointText point
            _ -> ""

pointText :: Point -> Text
pointText point =
    " at slot "
        <> T.pack (show (pointSlot point))
        <> ", confirmations "
        <> T.pack (show (pointConfirmations point))

{- | A reason as one line a terminal can show: the words of the text, any
control character, a line end or an escape, taken for a space. The reason
is the words of a provider or of a ledger, which are not ours to send to
a terminal as they came.
-}
oneLine :: Text -> Text
oneLine =
    T.unwords
        . T.words
        . T.map (\c -> if isControl c then ' ' else c)
