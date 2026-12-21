{- |
Module      : Main
Description : Test setup for the devnet acceptance: put a carrier output and a plain output at a throwaway address
License     : Apache-2.0

This is test setup for the devnet acceptance of @cwt send@ and nothing
else: it is not a product feature and it is not installed. The legs that
measure what @send@ selects need an address that holds an output carrying
a reference script, or a datum, and a smaller plain output, and the
development network funds plain ada only.

It builds one transaction that spends one output of a funding wallet and
pays two outputs to the address given: a large one of 100 ada that
carries what @--carrier@ says (the Plutus script by its bytes, when it is one), and a small plain one of 10 ada. The rest
goes back to the funding wallet at a fixed fee. It writes the transaction
as a bundle v1, which @cwt sign@ and @cwt submit@ complete as they
complete any bundle. Throwaway keys and development networks only. It is
built with the flag @devnet-tools@, which the flake sets for the devnet
acceptance and nothing else sets: @cabal build -f devnet-tools
devnet-seed-outputs@.

> devnet-seed-outputs --funder ADDRESS --address ADDRESS
>     --tx-in TXID#INDEX --lovelace N
>     --carrier reference-script|plutus-reference-script|inline-datum
>               |datum-hash|none
>     [--plutus-script HEX --plutus-language v1|v2|v3]
>     --network-magic N --out FILE
-}
module Main (main) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx (mkBasicTx)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , mkBasicTxBody
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , datumTxOutL
    , mkBasicTxOut
    , referenceScriptTxOutL
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..), TxIx (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Scripts
    ( AlonzoScript (..)
    , PlutusScript (..)
    )
import Cardano.Ledger.Core (fromNativeScript)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (unsafeMakeSafeHash)
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.Plutus.Language (Plutus (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts (mkRequireSignature)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Address (addressText)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , bodyDeadline
    , bodyIdentity
    , encodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope (transactionEnvelope)
import Cardano.Wallet.Tools.Ledger.Recipient (parseAddress)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Short qualified as SBS
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((&), (.~))
import PlutusCore.Data qualified as PLC
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

-- | The fee: more than the least that any such transaction needs.
fee :: Integer
fee = 2000000

-- | The large output holds this much, the small one a tenth of it.
large, small :: Integer
large = 100000000
small = 10000000

main :: IO ()
main = do
    arguments <- getArgs
    let flag name = lookup name (pairs arguments)
        need name =
            maybe
                (die ("devnet-seed-outputs: " <> name <> " is needed"))
                pure
                (flag name)
    funderText <- need "--funder"
    addressText' <- need "--address"
    txIn <- need "--tx-in"
    lovelace <- need "--lovelace"
    carrier <- need "--carrier"
    magic <- need "--network-magic"
    out <- need "--out"
    funder <- addressOf "--funder" funderText
    target <- addressOf "--address" addressText'
    keyHash <- case funder of
        Addr _ (KeyHashObj hash) _ -> pure hash
        _ -> die "devnet-seed-outputs: --funder is not the address of a key"
    reference <-
        maybe
            (die "devnet-seed-outputs: --tx-in is TXID#INDEX")
            pure
            (txInOf txIn)
    available <- number "--lovelace" lovelace
    networkMagic <- number "--network-magic" magic
    plutus <- case (flag "--plutus-script", flag "--plutus-language") of
        (Just hex, Just language) -> do
            bytes <-
                either
                    (const (die "devnet-seed-outputs: --plutus-script is hex"))
                    pure
                    (B16.decode (BC.pack hex))
            let binary = Plutus (PlutusBinary (SBS.toShort bytes))
            case language of
                "v1" -> pure (Just (PlutusScript (ConwayPlutusV1 binary)))
                "v2" -> pure (Just (PlutusScript (ConwayPlutusV2 binary)))
                "v3" -> pure (Just (PlutusScript (ConwayPlutusV3 binary)))
                _ -> die "devnet-seed-outputs: --plutus-language is v1, v2 or v3"
        _ -> pure Nothing
    let script =
            fromNativeScript @ConwayEra
                (mkRequireSignature (coerceKeyRole keyHash))
        datum = Data (PLC.I 42) :: Data ConwayEra
        carried :: TxOut ConwayEra -> Maybe (TxOut ConwayEra)
        carried base = case carrier of
            "reference-script" ->
                Just (base & referenceScriptTxOutL .~ SJust script)
            "plutus-reference-script" ->
                (\plutusScript -> base & referenceScriptTxOutL .~ SJust plutusScript)
                    <$> plutus
            "inline-datum" ->
                Just (base & datumTxOutL .~ Datum (dataToBinaryData datum))
            "datum-hash" ->
                Just (base & datumTxOutL .~ DatumHash (hashData datum))
            "none" -> Just base
            _ -> Nothing
        value n = MaryValue (Coin n) mempty
    largeOutput <-
        maybe
            ( die
                "devnet-seed-outputs: --carrier is reference-script, plutus-reference-script (with --plutus-script and --plutus-language), inline-datum, datum-hash or none"
            )
            pure
            (carried (mkBasicTxOut target (value large)))
    let body =
            mkBasicTxBody
                & inputsTxBodyL .~ Set.singleton reference
                & outputsTxBodyL
                    .~ StrictSeq.fromList
                        [ largeOutput
                        , mkBasicTxOut target (value small)
                        , mkBasicTxOut
                            funder
                            (value (available - large - small - fee))
                        ]
                & feeTxBodyL .~ Coin fee
        tx = mkBasicTx body
        bundle =
            Bundle
                { bundleCommand = "devnet-seed-outputs"
                , bundleNetworkMagic = fromInteger networkMagic
                , bundleStateToken = Nothing
                , bundleProducers = Nothing
                , bundleSigners = addressText funder :| []
                , bundleTransactions =
                    BundleTransaction
                        { bundleTxIdentity = bodyIdentity tx
                        , bundleTxEnvelope = transactionEnvelope tx
                        , bundleTxDeadline = bodyDeadline tx
                        , bundleTxEffects =
                            [ T.pack
                                ( "test setup: a large output with "
                                    <> carrier
                                    <> " and a small plain output to "
                                    <> addressText'
                                )
                            ]
                        }
                        :| []
                }
    BS.writeFile out (encodeBundle bundle)
  where
    pairs (name : value : rest) = (name, value) : pairs rest
    pairs _ = []
    number name text =
        maybe
            (die ("devnet-seed-outputs: " <> name <> " is a whole number"))
            pure
            (readMaybe text)
    addressOf name text =
        either
            (die . (("devnet-seed-outputs: " <> name <> ": ") <>))
            pure
            (parseAddress text)

-- | @TXID#INDEX@ as the reference of an output.
txInOf :: String -> Maybe TxIn
txInOf text = do
    let (identity, rest) = break (== '#') text
    index <- readMaybe (drop 1 rest)
    bytes <- either (const Nothing) Just (B16.decode (BC.pack identity))
    hash <- hashFromBytes bytes
    pure (TxIn (TxId (unsafeMakeSafeHash hash)) (TxIx index))
