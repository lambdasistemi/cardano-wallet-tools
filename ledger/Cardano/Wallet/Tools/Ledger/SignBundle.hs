{- |
Module      : Cardano.Wallet.Tools.Ledger.SignBundle
Description : What a signer sees of a bundle, and the witnesses it signs
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The two halves of signing a bundle that need the ledger and no file. The
signer's view is computed from the decoded bodies, never from what the
bundle says: the network, where names come from and the bundle's signer
list, then each transaction's identity, the net flow by owner, its validity bounds, its fee and each output's address, ADA and
number of assets, then the rows of its asset-flow view. What the builder
says about its transactions is not shown. The witnesses are one raw pair of key and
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
    , signingEntry
    , SignRefusal (..)
    , renderSignRefusal
    , renderNoMatchingSigner
    ) where

import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , outputsTxBodyL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, TxBody, eraProtVerHigh)
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Address
    ( enterpriseAddress
    , keyHashOfVerificationKey
    )
import Cardano.Wallet.Tools.Ledger.Amount (adaText)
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
    , markedLocal
    )
import Cardano.Wallet.Tools.Ledger.Names
    ( namesOf
    , namesSourceLine
    , signerEntry
    , signerListLines
    )
import Cardano.Wallet.Tools.Ledger.NetworkTime (networkName)
import Cardano.Wallet.Tools.Ledger.Resolution
    ( noResolution
    , resolveBundle
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( PinStatus (..)
    , assetFlowLines
    , identityLine
    , noRulesLine
    , visible
    )
import Cardano.Wallet.Tools.Ledger.SignView
    ( byronInputLines
    , netFlowLines
    , outputDatumLines
    , outputScriptLines
    , outputText
    , transactionSections
    , validityLines
    )
import Cardano.Wallet.Tools.Sign
    ( DetachedWitness (..)
    , Signer (..)
    , TxBodyBytes (..)
    )
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Foldable (toList)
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

{- | The refusal as @sign@ words it, before any signature: a key that is no
signer says so first, and that nothing was written. Every other refusal
reads as 'renderSignRefusal' has it.
-}
renderNoMatchingSigner :: SignRefusal -> String
renderNoMatchingSigner = \case
    SignKeyNotASigner address keyHash ->
        "No matching signer. No witness written. The signing key "
            <> Text.unpack address
            <> " (key hash "
            <> hexText keyHash
            <> ") is not among the bundle's signers"
    other -> renderSignRefusal other

{- | The lines a signer reads before asking for the passphrase, on
standard error: the network of the bundle; the rule set package that is
applied, with whether its identity was pinned, or the line that says no
rules are applied; the line that says which context layer is in use; the
signer's own overlay joined to the package, when there is one; where names come from and the bundle's signer list; then, for each
transaction in order, its identity, the net flow by owner, its validity
bounds, its fee, the treasury donation when it has one, and each output as
the decoded body pays it, then its asset-flow rows, named by the rule
set's overlay when there is one, with the signer's own labels marked
@[local]@. Every address and key of the other rows is followed by its name
or @unnamed@. When the asset-flow rows cannot be rendered, one line says
why.
-}
signerView
    :: Maybe (PinStatus, RuleSetPackage)
    -> Text
    -> Maybe LocalOverlay
    -> Bundle
    -> [Text]
signerView applied context local bundle =
    [ "network: " <> networkName (bundleNetworkMagic bundle)
    , maybe noRulesLine (uncurry identityLine) applied
    , context
    ]
        <> foldMap (foldMap pure . localLine) local
        <> [namesSourceLine rules local]
        <> signerListLines names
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
    names = namesOf rules local (bundleSigners bundle)
    -- the asset-flow rows read the labels from the package's overlay
    marked = maybe id markedLocal local <$> rules
    resolution = fromRight noResolution (resolveBundle bundle)
    -- a bundle without producers resolves nothing, so it has no flow even
    -- for a transaction that has no input to resolve
    carried = resolution <$ bundleProducers bundle
    flow tx =
        ( case assetFlowLines marked resolution tx of
            Left why ->
                ["  asset flow cannot be shown: " <> visible why]
            Right rows -> map ("  " <>) rows
        )
            <> map ("  " <>) (byronInputLines names resolution tx)
    decoded tx = case decodeTransactionEnvelope (bundleTxEnvelope tx) of
        Left why -> ["  cannot be decoded: " <> Text.pack why]
        Right transaction ->
            let body = transaction ^. bodyTxL
            in  netFlowLines names carried tx transaction
                    <> validityLines (bundleNetworkMagic bundle) transaction
                    <> feeLines body
                    <> concat
                        [ ( "  output "
                                <> Text.pack (show index)
                                <> ": "
                                <> outputText names out
                          )
                            : ( outputDatumLines rules transaction out
                                    <> outputScriptLines names out
                              )
                        | (index, out) <-
                            zip [0 :: Int ..] (toList (body ^. outputsTxBodyL))
                        ]
                    <> transactionSections rules names resolution tx transaction

{- | The fee line, and right after it the line of the treasury donation
(body field 22) when the body donates anything.
-}
feeLines :: TxBody TopTx ConwayEra -> [Text]
feeLines body =
    ("  fee " <> adaText (body ^. feeTxBodyL) <> " ADA")
        : [ "  donation " <> adaText donated <> " ADA"
          | donated /= Coin 0
          ]
  where
    donated = body ^. treasuryDonationTxBodyL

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

{- | The entry of the signer list the verification key is, as the line that
names the signer says it: every place it has, or nothing for a key that
is not listed.
-}
signingEntry :: Bundle -> ByteString -> Maybe Text
signingEntry bundle vkey =
    keyHashOfVerificationKey vkey >>= signerEntry (bundleSigners bundle)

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
