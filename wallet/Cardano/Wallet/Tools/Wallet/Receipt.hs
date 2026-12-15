{- |
Module      : Cardano.Wallet.Tools.Wallet.Receipt
Description : What a run of submit says it did, per transaction
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The receipt of @submit@: the hash of the exact bytes of the bundle file,
how the run ended, and for each transaction of the bundle, in its order,
what became of it and what the builder claims it does. Claims are the
builder's words and are kept apart from what the run observed. A receipt
names no secret: nothing it holds comes from a key, a passphrase or a
token.
-}
module Cardano.Wallet.Tools.Wallet.Receipt
    ( Receipt (..)
    , Entry (..)
    , Outcome (..)
    , How (..)
    , Point (..)
    , renderReceipt
    ) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)

-- | How a confirmed transaction came to be on the chain.
data How
    = -- | this run sent it and saw it on the chain
      Sent
    | -- | the chain held it already, and it was not sent again
      Found
    deriving stock (Eq, Show)

-- | The block that holds a transaction, and the confirmations it has.
data Point = Point
    { pointSlot :: Word64
    , pointBlockHash :: ByteString
    , pointConfirmations :: Word64
    }
    deriving stock (Eq, Show)

-- | What became of one transaction.
data Outcome
    = -- | on the chain
      Confirmed How (Maybe Point)
    | -- | sent, and the run does not know whether the chain took it
      SentUnknown
    | -- | the run stopped before it
      NotSent
    | -- | refused by the ledger, with the ledger's answer
      Refused Text
    deriving stock (Eq, Show)

-- | One transaction of the bundle.
data Entry = Entry
    { entryIdentity :: ByteString
    , entryOutcome :: Outcome
    , entryClaims :: [Text]
    -- ^ what the builder says the transaction does
    }
    deriving stock (Eq, Show)

-- | The receipt of a run.
data Receipt = Receipt
    { receiptBundleHash :: ByteString
    , receiptOutcome :: Text
    -- ^ how the run ended
    , receiptReason :: Maybe Text
    -- ^ why it stopped, when it did
    , receiptEntries :: [Entry]
    }
    deriving stock (Eq, Show)

-- | The receipt as one line of JSON, with its newline.
renderReceipt :: Receipt -> ByteString
renderReceipt receipt =
    BSL.toStrict (encode (receiptValue receipt)) <> "\n"

receiptValue :: Receipt -> Value
receiptValue receipt =
    object $
        [ "bundleHash" .= hex (receiptBundleHash receipt)
        , "outcome" .= receiptOutcome receipt
        ]
            <> maybe [] (\reason -> ["reason" .= reason]) (receiptReason receipt)
            <> ["transactions" .= map entryValue (receiptEntries receipt)]

entryValue :: Entry -> Value
entryValue entry =
    object $
        [ "identity" .= hex (entryIdentity entry)
        , "claims" .= entryClaims entry
        ]
            <> case entryOutcome entry of
                Confirmed how point ->
                    [ "outcome" .= ("confirmed" :: Text)
                    , "how" .= (case how of Sent -> "sent"; Found -> "found" :: Text)
                    ]
                        <> maybe [] pointFields point
                SentUnknown -> ["outcome" .= ("sent-unknown" :: Text)]
                NotSent -> ["outcome" .= ("not-sent" :: Text)]
                Refused answer ->
                    [ "outcome" .= ("refused" :: Text)
                    , "ledgerAnswer" .= answer
                    ]
  where
    pointFields point =
        [ "chainPoint"
            .= object
                [ "slot" .= pointSlot point
                , "blockHash" .= hex (pointBlockHash point)
                ]
        , "confirmations" .= pointConfirmations point
        ]

hex :: ByteString -> Text
hex = TE.decodeUtf8 . B16.encode
