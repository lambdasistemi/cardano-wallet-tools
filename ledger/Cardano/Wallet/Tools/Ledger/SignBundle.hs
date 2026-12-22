{- |
Module      : Cardano.Wallet.Tools.Ledger.SignBundle
Description : What a signer sees of a bundle, and the witnesses it signs
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The two halves of signing a bundle that need the ledger and no file. The
signer's view is computed from the decoded bodies, never from what the
bundle says: each transaction's identity, its fee and each output's
address, lovelace and number of assets, then the rows of its asset-flow
view. What the builder says about its transactions is not shown. The witnesses are one raw pair of key and
signature per transaction, signed over the body hash of the transaction
as the ledger decodes it; a key that is not among the bundle's signers
signs nothing that is returned.
-}
module Cardano.Wallet.Tools.Ledger.SignBundle
    ( -- * What the signer sees
      signerView

      -- * Witnesses
    , bundleWitnesses
    , checkSignerListed
    , SignRefusal (..)
    , renderSignRefusal
    ) where

import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , outputsTxBodyL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (addrTxOutL, valueTxOutL)
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, TxBody, eraProtVerHigh)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Tx.RuleSet (RuleSetPackage, packageOverlay)
import Cardano.Wallet.Tools.Ledger.Address
    ( enterpriseAddress
    , keyHashOfVerificationKey
    )
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleRefusal
    , BundleTransaction (..)
    , bundleRefusals
    , renderBundleRefusal
    , signerKeyHashes
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    , hexText
    )
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , localLine
    )
import Cardano.Wallet.Tools.Ledger.Resolution
    ( noResolution
    , resolveBundle
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( PinStatus (..)
    , assetFlowLines
    , byronInputLines
    , identityLine
    , noRulesLine
    , visible
    )
import Cardano.Wallet.Tools.Ledger.SignView
    ( addressSpelling
    , assetsText
    , labelText
    , outputDatumLines
    , outputScriptLines
    , overlayNames
    , transactionSections
    )
import Cardano.Wallet.Tools.Sign
    ( DetachedWitness (..)
    , Signer (..)
    , TxBodyBytes (..)
    )
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Lens.Micro ((^.))

-- | Why a bundle was not signed. None names a key or a passphrase.
data SignRefusal
    = -- | the offline checks of the bundle failed
      SignBundleRefused BundleRefusal
    | -- | the key that signs is not among the bundle's signers, carrying
      -- its address on the bundle's network and its key hash
      SignKeyNotASigner Text ByteString
    | -- | a transaction whose envelope does not decode, carrying its identity
      SignUndecodable ByteString
    | -- | the signer produced a key that is no verification key
      SignNoVerificationKey
    deriving stock (Eq, Show)

-- | One line naming the refusal.
renderSignRefusal :: SignRefusal -> String
renderSignRefusal = \case
    SignBundleRefused refusal -> renderBundleRefusal refusal
    SignKeyNotASigner address keyHash ->
        "the signing key "
            <> Text.unpack address
            <> " (key hash "
            <> hexText keyHash
            <> ") is not among the bundle's signers; no witness written"
    SignUndecodable identity ->
        "the transaction "
            <> hexText identity
            <> " does not decode to a Conway transaction"
    SignNoVerificationKey -> "the signer gave no verification key"

{- | The lines a signer reads before asking for the passphrase, on
standard error: the rule set package that is applied, with whether its
identity was pinned, or the line that says no rules are applied; the
signer's own overlay joined to it, when there is one; then, for each
transaction in order, its identity, its fee, the treasury donation when it
has one, and each output as the decoded body pays it, with the label the
overlay gives its address when it names it, as an input row does, then its
asset-flow rows, named by the rule set's overlay when there is one. When the
rows cannot be rendered, one line says why.
-}
signerView
    :: Maybe (PinStatus, RuleSetPackage)
    -> Maybe LocalOverlay
    -> Bundle
    -> [Text]
signerView applied local bundle =
    [maybe noRulesLine (uncurry identityLine) applied]
        <> foldMap (pure . localLine) local
        <> concat (zipWith one [1 :: Int ..] transactions)
  where
    rules = snd <$> applied
    transactions = toList (bundleTransactions bundle)
    total = length transactions
    one n tx =
        ( "transaction "
            <> Text.pack (show n)
            <> " of "
            <> Text.pack (show total)
            <> ": "
            <> Text.pack (hexText (bundleTxIdentity tx))
        )
            : decoded tx
                <> flow tx
    names = maybe Map.empty overlayNames (rules >>= packageOverlay)
    resolution = fromRight noResolution (resolveBundle bundle)
    flow tx =
        ( case assetFlowLines rules resolution tx of
            Left why ->
                ["  asset flow cannot be shown: " <> visible why]
            Right rows -> map ("  " <>) rows
        )
            <> map ("  " <>) (byronInputLines resolution tx)
    decoded tx = case decodeTransactionEnvelope (bundleTxEnvelope tx) of
        Left why -> ["  cannot be decoded: " <> Text.pack why]
        Right transaction ->
            let body = transaction ^. bodyTxL
            in  feeLines body
                    <> concat
                        [ ( "  output "
                                <> Text.pack (show index)
                                <> ": "
                                <> addressSpelling (out ^. addrTxOutL)
                                <> labelText names (out ^. addrTxOutL)
                                <> " "
                                <> Text.pack (show lovelace)
                                <> " lovelace, "
                                <> assetsText (out ^. valueTxOutL)
                          )
                            : ( outputDatumLines rules transaction out
                                    <> outputScriptLines rules out
                              )
                        | (index, out) <-
                            zip [0 :: Int ..] (toList (body ^. outputsTxBodyL))
                        , let MaryValue (Coin lovelace) _ = out ^. valueTxOutL
                        ]
                    <> transactionSections rules resolution tx transaction

{- | The fee line, and right after it the line of the treasury donation
(body field 22) when the body donates anything.
-}
feeLines :: TxBody TopTx ConwayEra -> [Text]
feeLines body =
    ("  fee " <> Text.pack (show fee) <> " lovelace")
        : [ "  donation " <> Text.pack (show donated) <> " lovelace"
          | donated /= 0
          ]
  where
    Coin fee = body ^. feeTxBodyL
    Coin donated = body ^. treasuryDonationTxBodyL

{- | The witness of every transaction of the bundle, in order, with the
identity it is for: the bundle is checked, each body is signed over the
bytes the ledger holds for it, and the key that signed must be the
payment key of one of the bundle's signers. Nothing is written.
-}
bundleWitnesses
    :: Signer IO
    -> Bundle
    -> IO (Either SignRefusal [(ByteString, DetachedWitness)])
bundleWitnesses signer bundle = case bundleRefusals bundle of
    refusal : _ -> pure (Left (SignBundleRefused refusal))
    [] -> do
        signed <- traverse sign (toList (bundleTransactions bundle))
        pure (sequenceA signed >>= traverse membership)
  where
    sign tx = case decodeTransactionEnvelope (bundleTxEnvelope tx) of
        Left _ -> pure (Left (SignUndecodable (bundleTxIdentity tx)))
        Right transaction -> do
            witness <-
                signTxBody signer . TxBodyBytes $
                    serialize'
                        (eraProtVerHigh @ConwayEra)
                        (transaction ^. bodyTxL)
            pure (Right (bundleTxIdentity tx, witness))
    membership (identity, witness) =
        (identity, witness)
            <$ checkSignerListed bundle (detachedWitnessVKey witness)

{- | The verification key is the payment key of one of the bundle's
signers, or the refusal naming the key by its address on the bundle's
network and its key hash. It is the one comparison of a key with the
signers: the check right after the key is opened and the check on every
witness are this function.
-}
checkSignerListed :: Bundle -> ByteString -> Either SignRefusal ()
checkSignerListed bundle vkey =
    case ( keyHashOfVerificationKey vkey
         , enterpriseAddress (bundleNetworkMagic bundle) vkey
         ) of
        (Just keyHash, Just address)
            | keyHash `elem` signerKeyHashes (bundleSigners bundle) ->
                Right ()
            | otherwise -> Left (SignKeyNotASigner address keyHash)
        _ -> Left SignNoVerificationKey
