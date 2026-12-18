{- |
Module      : Cardano.Wallet.Tools.Wallet.Chain
Description : What the wallet reads of the chain to pay, as ledger values
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The three reads of @send@, each through the read provider of the chain
backend and nothing else: the network the provider serves, the outputs
at the wallet's address and the protocol parameters. The answers are the
records of haskell-lockness; what leaves this module is what the payment
of the ledger layer takes: the network as a number, the outputs as
ledger references and outputs, the parameters as ledger parameters. A
read that fails, or an answer that is not what was asked, is a reason in
words and never a guess.

The parameters the ledger reads of a payment are the fee per byte, the
fixed fee, the coins per output byte and the protocol version; the
others of the record are not read.
-}
module Cardano.Wallet.Tools.Wallet.Chain
    ( servedNetwork
    , walletOutputs
    , producersOf
    , protocolParameters
    , parametersOf
    ) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr, serialiseAddr)
import Cardano.Ledger.Api.PParams
    ( PParams
    , emptyPParams
    , ppCoinsPerUTxOByteL
    , ppProtocolVersionL
    , ppTxFeeFixedL
    , ppTxFeePerByteL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL)
import Cardano.Ledger.BaseTypes (ProtVer (..), TxIx (..), mkVersion)
import Cardano.Ledger.Coin
    ( Coin (..)
    , CoinPerByte (..)
    , CompactForm (..)
    )
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (unsafeMakeSafeHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Producer (..)
    , producerOfMaterial
    )
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Cardano.Wallet.Tools.Ledger.Submit (decodeOutput)
import Cardano.Wallet.Tools.Wallet.Backend (trySync)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32, Word64)
import Lens.Micro ((&), (.~), (^.))
import Lockness.Seam.Objects qualified as L
import Lockness.Seam.Provider (Provider (..))

{- | The network the provider says it serves, asked on behalf of the
network the settings select: its answer, or what a provider that refuses
the question says it serves, or why it cannot say.
-}
servedNetwork :: Provider -> Word32 -> IO (Either Text Word64)
servedNetwork provider settings =
    trySync
        ( providerServedNetwork
            provider
            (L.ServedNetworkRequest (L.Network (fromIntegral settings)))
        )
        >>= \case
            Left e -> pure (Left (T.pack (show e)))
            Right (Right answer) ->
                pure (served <$> forNetwork settings answer)
            Right (Left (L.RefuseWrongNetwork wrong)) ->
                pure (Right (served (L.wrongServed wrong)))
            Right (Left (L.RefuseUnavailable (L.UnavailableRefusal why))) ->
                pure (Left why)
            Right (Left other) -> pure (Left (T.pack (show other)))
  where
    served (L.Network n) = n

{- | The unspent outputs at an address, by their references. An answer that
holds an output of another address, or one that is not an output, is
refused: the wallet pays out of what is its own.
-}
walletOutputs
    :: Provider
    -> Word32
    -> Addr
    -> IO (Either Text (Map TxIn (TxOut ConwayEra)))
walletOutputs provider settings wallet =
    trySync
        ( providerOutputs
            provider
            ( L.OutputsRequest
                (L.Network (fromIntegral settings))
                L.AtTip
                (L.QueryAddress (L.Address (serialiseAddr wallet)))
            )
        )
        >>= \case
            Left e -> pure (Left (T.pack (show e)))
            Right (Left refusal) -> pure (Left (T.pack (show refusal)))
            Right (Right answer) ->
                pure
                    ( forNetwork settings answer
                        >>= fmap Map.fromList . traverse entry
                    )
  where
    entry (L.OutputEntry (L.TxInput (L.TxId identity) index) (L.Output bytes)) = do
        reference <- maybe
            (Left "the provider named an output by a bad transaction id")
            Right
            $ do
                hash <- hashFromBytes identity
                pure
                    (TxIn (TxId (unsafeMakeSafeHash hash)) (TxIx (fromIntegral index)))
        out <-
            either
                ( \why ->
                    Left
                        ("the provider returned bytes that are not an output: " <> T.pack why)
                )
                Right
                (decodeOutput bytes)
        if out ^. addrTxOutL == wallet
            then Right (reference, out)
            else
                Left
                    "the provider returned an output that is not at the wallet's address"

{- | The transactions that produced the given outputs, by the identities
of their bodies: each read once from the chain and put together as a
producer of a bundle. A transaction the chain does not serve, or serves
as something that is not a transaction of the era, or as another
transaction than the one asked for, is a reason in words naming it.
-}
producersOf
    :: Provider -> Word32 -> [BS.ByteString] -> IO (Either Text [Producer])
producersOf provider settings ids = case nonEmpty (nubOrd ids) of
    Nothing -> pure (Right [])
    Just wanted ->
        trySync
            ( providerTransactions
                provider
                ( L.TransactionsRequest
                    (L.Network (fromIntegral settings))
                    (fmap L.TxId wanted)
                )
            )
            >>= \case
                Left e -> pure (Left (T.pack (show e)))
                Right (Left refusal) -> pure (Left (T.pack (show refusal)))
                Right (Right answer) ->
                    pure
                        ( forNetwork settings answer
                            >>= traverse (uncurry one)
                                . zip (toList wanted)
                                . toList
                        )
  where
    one identity = \case
        L.TransactionNotFound ->
            Left
                ( "the chain does not hold the transaction "
                    <> T.pack (hexText identity)
                )
        L.TransactionFound
            ( L.TxMaterial
                    (L.TransactionBody body)
                    (L.WitnessSet witnesses)
                    auxiliary
                    valid
                ) -> do
                producer <-
                    producerOfMaterial
                        body
                        witnesses
                        valid
                        (fmap (\(L.AuxiliaryData a) -> a) auxiliary)
                if producerIdentity producer == identity
                    then Right producer
                    else
                        Left
                            ( "the chain served another transaction than "
                                <> T.pack (hexText identity)
                            )

-- | The protocol parameters the provider serves, as the ledger takes them.
protocolParameters
    :: Provider -> Word32 -> IO (Either Text (PParams ConwayEra))
protocolParameters provider settings =
    trySync
        ( providerProtocolParameters
            provider
            ( L.ProtocolParametersRequest
                (L.Network (fromIntegral settings))
                L.AtTip
            )
        )
        >>= \case
            Left e -> pure (Left (T.pack (show e)))
            Right (Left refusal) -> pure (Left (T.pack (show refusal)))
            Right (Right answer) ->
                pure (forNetwork settings answer >>= parametersOf)

{- | The ledger parameters of a record of the provider: the fee per byte,
the fixed fee, the coins per output byte and the protocol version.
-}
parametersOf
    :: L.ProtocolParameters -> Either Text (PParams ConwayEra)
parametersOf record = do
    version <-
        maybe
            (Left "the protocol version is not one of the ledger's")
            Right
            (mkVersion (L.versionMajor (L.ppProtocolVersion record)))
    pure $
        emptyPParams
            & ppTxFeePerByteL .~ CoinPerByte (CompactCoin (L.ppMinFeeA record))
            & ppTxFeeFixedL .~ Coin (fromIntegral (L.ppMinFeeB record))
            & ppCoinsPerUTxOByteL
                .~ CoinPerByte (CompactCoin (L.ppCoinsPerUtxoByte record))
            & ppProtocolVersionL
                .~ ProtVer
                    version
                    (fromIntegral (L.versionMinor (L.ppProtocolVersion record)))

{- | What an answer holds, when it says it is for the network that was asked
and no other: an answer that contradicts itself about its network, whatever
else it says, is not read.
-}
forNetwork :: Word32 -> L.OperationAnswer a w -> Either Text a
forNetwork settings answer
    | L.answerNetwork answer == L.Network (fromIntegral settings) =
        Right (L.answerValue answer)
    | otherwise =
        Left
            ( "the provider answered for network "
                <> T.pack (show (networkNumber (L.answerNetwork answer)))
                <> ", not for network "
                <> T.pack (show settings)
            )
  where
    networkNumber (L.Network n) = n
