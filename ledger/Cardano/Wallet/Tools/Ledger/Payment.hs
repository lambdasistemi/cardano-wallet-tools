{- |
Module      : Cardano.Wallet.Tools.Ledger.Payment
Description : A payment of ada and tokens as an unsigned Conway body
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The ledger instantiation of the pure selection: the wallet's outputs and
the recipients as ledger values, the minimum ada of an output from
'getMinCoinTxOut', the minimum fee from the ledger's own estimate for a
transaction with one key witness, and the unsigned Conway body that
results together with the summary a person confirms before signing.
-}
module Cardano.Wallet.Tools.Ledger.Payment
    ( -- * Request
      Recipient (..)

      -- * Result
    , Payment (..)
    , PaymentSummary (..)
    , RecipientLine (..)
    , PaymentRefusal (..)
    , HoldingGroup (..)
    , Holding (..)

      -- * Building
    , buildPayment
    , paymentSummary
    , holdings
    , renderHoldings
    , renderAda
    , renderAsset

      -- * The ledger arithmetic handed to the selection
    , minimumAda
    , minimumFee
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr)
import Cardano.Ledger.Api.Scripts.Data (Datum (..))
import Cardano.Ledger.Api.Tx (getMinFeeTx, mkBasicTx)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , mkBasicTxBody
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( datumTxOutL
    , getMinCoinTxOut
    , mkBasicTxOut
    , referenceScriptTxOutL
    , valueTxOutL
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (PParams, TopTx, TxBody, TxOut)
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Tools (addDummyWitsTx)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Address (addressText)
import Cardano.Wallet.Tools.Selection.Strategy
    ( Candidate (..)
    , Draft (..)
    , Output (..)
    , Selection (..)
    , Shortfall
    , Strategy (LargestFirst)
    , Value
    , lovelaceOf
    , selectPayment
    , tokensOf
    , valueFromParts
    )
import Cardano.Wallet.Tools.Selection.Strategy qualified as Selection
import Data.Bifunctor (first)
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lens.Micro ((&), (.~), (^.))

-- | What a recipient is to receive: an address, ada and tokens.
data Recipient = Recipient
    { recipientAddress :: !Addr
    , recipientValue :: !MaryValue
    }
    deriving stock (Eq, Show)

-- | A recipient as the summary shows it.
data RecipientLine = RecipientLine
    { lineAddress :: !Addr
    , lineRequested :: !MaryValue
    , lineSent :: !MaryValue
    }
    deriving stock (Eq, Show)

-- | What leaves the wallet, as shown before signing.
data PaymentSummary = PaymentSummary
    { summaryRecipients :: [RecipientLine]
    , summaryFee :: !Coin
    , summaryFeeDust :: !Coin
    -- ^ Leftover ada added to the fee because it could not be change.
    , summaryChange :: !(Maybe MaryValue)
    , summaryLeaving :: !MaryValue
    -- ^ What the recipients receive and the fee; the change excluded.
    }
    deriving stock (Eq, Show)

-- | An unsigned body and the summary of what it does.
data Payment = Payment
    { paymentBody :: !(TxBody TopTx ConwayEra)
    , paymentView :: !PaymentSummary
    }
    deriving stock (Eq, Show)

-- | Why no payment was built.
data PaymentRefusal
    = NoRecipients
    | -- | A recipient asks for a negative amount of ada or a token.
      NonPositiveRequest !Addr
    | Insufficient !(Shortfall Asset)
    deriving stock (Eq, Show)

-- | A token: its policy and its name.
type Asset = (PolicyID, AssetName)

{- | The payment of the recipients out of the wallet's outputs, change
back to the wallet address. Every output given must be one the wallet's
single key unlocks: the fee allows one key witness.

Only the outputs that are money are spent: one that carries a reference
script, an inline datum or a datum hash is left alone, at any amount (see
'spendable'). The shortfall of a payment those outputs alone could cover
is the shortfall of the rest.
-}
buildPayment
    :: PParams ConwayEra
    -> Addr
    -> Map TxIn (TxOut ConwayEra)
    -> [Recipient]
    -> Either PaymentRefusal Payment
buildPayment params wallet outputs recipients
    | null recipients = Left NoRecipients
    | (r : _) <- filter (negative . recipientValue) recipients =
        Left (NonPositiveRequest (recipientAddress r))
    | otherwise =
        first Insufficient $
            fmap
                (payment wallet)
                ( selectPayment
                    LargestFirst
                    (minimumAda params)
                    (minimumFee params wallet)
                    (minimumAda params wallet)
                    [ Selection.Recipient
                        (recipientAddress r)
                        (toValue (recipientValue r))
                    | r <- recipients
                    ]
                    [ Candidate ref (toValue (out ^. valueTxOutL))
                    | (ref, out) <- Map.toList outputs
                    , spendable out
                    ]
                )

{- | An output the wallet may spend: it carries no reference script and no
datum. A deployed reference script is read by other transactions, and an
output with a datum is read by whatever put the datum there; spending
either destroys what it carries, whatever it is worth in ada. Outputs that
hold tokens are spendable.
-}
spendable :: TxOut ConwayEra -> Bool
spendable out = noScript && noDatum
  where
    noScript = case out ^. referenceScriptTxOutL of
        SNothing -> True
        SJust _ -> False
    noDatum = case out ^. datumTxOutL of
        NoDatum -> True
        _ -> False

-- | Where the wallet's ada is: what 'buildPayment' does with an output.
data HoldingGroup
    = -- | spent: no token, no script, no datum
      PlainOutputs
    | -- | spent: tokens, and no script and no datum
      TokenOutputs
    | -- | left alone: carries a reference script
      ScriptOutputs
    | -- | left alone: carries a datum and no reference script
      DatumOutputs
    deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | The ada and the count of the outputs in one group.
data Holding = Holding
    { holdingGroup :: !HoldingGroup
    , holdingAda :: !Integer
    , holdingCount :: !Int
    }
    deriving stock (Eq, Show)

{- | The wallet's outputs by group, in the order of 'HoldingGroup', one
entry for each group with an output. Every output is in exactly one
group, and the groups sum to the outputs given. The outputs 'buildPayment'
may spend are exactly those of the first two groups: the split is made by
'spendable', the rule of the selection.
-}
holdings :: Map TxIn (TxOut ConwayEra) -> [Holding]
holdings outputs =
    [ Holding g (sum (map fst here)) (length here)
    | g <- [minBound .. maxBound]
    , let here = [held | held@(_, group) <- grouped, group == g]
    , not (null here)
    ]
  where
    grouped =
        [ (coinOf (out ^. valueTxOutL), groupOf out) | out <- Map.elems outputs
        ]
    groupOf out
        | spendable out = if tokenless out then PlainOutputs else TokenOutputs
        | otherwise = case out ^. referenceScriptTxOutL of
            SJust _ -> ScriptOutputs
            SNothing -> DatumOutputs
    tokenless out = case out ^. valueTxOutL of
        MaryValue _ (MultiAsset m) -> Map.null m

{- | The lines that say where the wallet's ada is: the total and each group
that has an output, then what 'buildPayment' can spend and that it leaves
the rest alone.
-}
renderHoldings :: [Holding] -> [Text]
renderHoldings held =
    [ "the wallet holds "
        <> renderAda (sum (map holdingAda held))
        <> " in "
        <> outputsText (sum (map holdingCount held))
        <> if null held then "" else ":"
    ]
        <> [ "  "
            <> groupName (holdingGroup h)
            <> ": "
            <> renderAda (holdingAda h)
            <> " in "
            <> outputsText (holdingCount h)
           | h <- held
           ]
        <> [ "send can spend "
                <> renderAda
                    ( sum
                        [ holdingAda h
                        | h <- held
                        , holdingGroup h <= TokenOutputs
                        ]
                    )
                <> ", in the plain outputs and the outputs holding tokens; it leaves alone the outputs carrying a reference script or a datum"
           ]
  where
    outputsText n
        | n == 1 = "1 output"
        | otherwise = T.pack (show n) <> " outputs"
    groupName = \case
        PlainOutputs -> "plain outputs"
        TokenOutputs -> "outputs holding tokens"
        ScriptOutputs -> "outputs carrying a reference script"
        DatumOutputs -> "outputs carrying a datum and no reference script"

-- | The lines a person reads before confirming.
paymentSummary :: Payment -> [Text]
paymentSummary Payment{paymentView = view} =
    map recipientLine (summaryRecipients view)
        <> [feeLine]
        <> [ maybe
                "no change"
                (\c -> "change " <> renderValue c <> " back to the wallet")
                (summaryChange view)
           , "total leaving the wallet " <> renderValue (summaryLeaving view)
           ]
  where
    recipientLine (RecipientLine addr requested sent) =
        "send "
            <> renderValue sent
            <> " to "
            <> addressText addr
            <> if requested == sent
                then ""
                else
                    " (requested "
                        <> renderAda (coinOf requested)
                        <> ", raised to the minimum the ledger requires)"
    Coin dust = summaryFeeDust view
    Coin fee = summaryFee view
    feeLine =
        "fee "
            <> renderAda fee
            <> if dust == 0
                then ""
                else
                    " (includes "
                        <> renderAda dust
                        <> " left over that could not be change)"

-- The selection's result as a body and its summary.
payment :: Addr -> Selection TxIn Addr Asset -> Payment
payment wallet sel =
    Payment
        { paymentBody = bodyOf wallet draft
        , paymentView =
            PaymentSummary
                { summaryRecipients =
                    [ RecipientLine
                        (outputAddress o)
                        (fromValue (outputRequested o))
                        (fromValue (outputSent o))
                    | o <- selectedOutputs sel
                    ]
                , summaryFee = Coin (selectedFee sel)
                , summaryFeeDust = Coin (selectedFeeDust sel)
                , summaryChange = fromValue <$> selectedChange sel
                , summaryLeaving =
                    mconcat (map (fromValue . outputSent) (selectedOutputs sel))
                        <> MaryValue (Coin (selectedFee sel)) mempty
                }
        }
  where
    draft =
        Draft
            { draftInputs = map candidateRef (selectedInputs sel)
            , draftOutputs =
                [(outputAddress o, outputSent o) | o <- selectedOutputs sel]
            , draftChange = selectedChange sel
            , draftFee = selectedFee sel
            }

-- | The unsigned body of a draft: change, when there is any, comes last.
bodyOf :: Addr -> Draft TxIn Addr Asset -> TxBody TopTx ConwayEra
bodyOf wallet d =
    mkBasicTxBody
        & inputsTxBodyL .~ Set.fromList (draftInputs d)
        & outputsTxBodyL
            .~ StrictSeq.fromList
                ( [mkBasicTxOut a (fromValue v) | (a, v) <- draftOutputs d]
                    <> [mkBasicTxOut wallet (fromValue c) | Just c <- [draftChange d]]
                )
        & feeTxBodyL .~ Coin (draftFee d)

{- | The ledger's minimum ada of an output carrying the value.

The selection asks that a change which reaches its minimum keeps reaching
it as it holds more ada. This holds here when the minimum of the change lies
strictly between 2^16 and 2^32 lovelace, the widths at which the ledger
encodes a coin: the minimum then does not move with the ada of the change.
At mainnet's 4310 lovelace per byte the change minimum is 0.84 to 22.4 ada.
Parameters with a cost per byte of 336 lovelace or less leave that range.
-}
minimumAda :: PParams ConwayEra -> Addr -> Value Asset -> Integer
minimumAda params addr v =
    unCoin (getMinCoinTxOut params (mkBasicTxOut addr (fromValue v)))

{- | The ledger's minimum fee of the draft with one key witness, as it
will be submitted.
-}
minimumFee
    :: PParams ConwayEra -> Addr -> Draft TxIn Addr Asset -> Integer
minimumFee params wallet d =
    unCoin
        ( getMinFeeTx
            params
            (addDummyWitsTx params (mkBasicTx (bodyOf wallet d)) 1 [])
            0
        )

negative :: MaryValue -> Bool
negative (MaryValue (Coin c) (MultiAsset m)) =
    c < 0 || any (any (<= 0)) m

toValue :: MaryValue -> Value Asset
toValue (MaryValue (Coin c) (MultiAsset m)) =
    valueFromParts
        c
        ( Map.fromList
            [ ((policy, name), q)
            | (policy, names) <- Map.toList m
            , (name, q) <- Map.toList names
            ]
        )

fromValue :: Value Asset -> MaryValue
fromValue v =
    MaryValue
        (Coin (lovelaceOf v))
        ( MultiAsset
            ( Map.fromListWith
                Map.union
                [ (policy, Map.singleton name q)
                | ((policy, name), q) <- Map.toList (tokensOf v)
                ]
            )
        )

coinOf :: MaryValue -> Integer
coinOf (MaryValue (Coin c) _) = c

-- | Ada as a person reads it: whole ada, a point, six places.
renderAda :: Integer -> Text
renderAda lovelace =
    T.pack (show whole)
        <> "."
        <> T.justifyRight 6 '0' (T.pack (show part))
        <> " ada"
  where
    (whole, part) = lovelace `divMod` 1_000_000

-- | A value: its ada, then each token by quantity, policy and name.
renderValue :: MaryValue -> Text
renderValue v@(MaryValue _ (MultiAsset m)) =
    renderAda (coinOf v)
        <> mconcat
            [ " + " <> T.pack (show q) <> " " <> renderAsset policy name
            | (policy, names) <- Map.toList m
            , (name, q) <- Map.toList names
            , q /= 0
            ]

-- | A token as a person reads it: the policy and the name, both in hex.
renderAsset :: PolicyID -> AssetName -> Text
renderAsset (PolicyID (ScriptHash policy)) (AssetName name) =
    hex (hashToBytes policy) <> "." <> hex (SBS.fromShort name)
  where
    hex = TE.decodeUtf8 . B16.encode
