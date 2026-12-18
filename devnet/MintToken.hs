{- |
Module      : Main
Description : Test setup for the devnet acceptance: mint one native token to a throwaway wallet
License     : Apache-2.0

This is test setup for the devnet acceptance of @cwt send@ and nothing
else: it is not a product feature and it is not installed. A wallet that
holds a native token is what the token legs of the acceptance pay with,
and the development network funds ada only.

It builds one transaction that spends one output of the wallet, mints
some of one asset under the native script that asks for the wallet's own
key, and pays the rest, with the minted tokens, back to the wallet at
a fixed fee. It writes the transaction as a bundle v1, which @cwt sign@
and @cwt submit@ complete as they complete any bundle, and prints the
policy of the token on standard output. Throwaway keys and development
networks only. It is built with the flag @devnet-tools@, which the flake sets for the
devnet acceptance and nothing else sets: @cabal build -f devnet-tools
devnet-mint-token@.

> devnet-mint-token --address ADDRESS --tx-in TXID#INDEX --lovelace N
>     --asset-name HEX --quantity N --network-magic N --out FILE
-}
module Main (main) where

import Cardano.Crypto.Hash (hashFromBytes, hashToBytes)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.Api.Tx (mkBasicTx, witsTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , mkBasicTxBody
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (mkBasicTxOut)
import Cardano.Ledger.Api.Tx.Wits (scriptTxWitsL)
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (fromNativeScript, hashScript)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..), unsafeMakeSafeHash)
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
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
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((&), (.~))
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

-- | The fee: more than the least that any such transaction needs.
fee :: Integer
fee = 2000000

main :: IO ()
main = do
    arguments <- getArgs
    let flag name = lookup name (pairs arguments)
        need name =
            maybe
                (die ("devnet-mint-token: " <> name <> " is needed"))
                pure
                (flag name)
    address <- need "--address"
    txIn <- need "--tx-in"
    lovelace <- need "--lovelace"
    assetName <- need "--asset-name"
    quantity <- need "--quantity"
    magic <- need "--network-magic"
    out <- need "--out"
    wallet <-
        either
            (die . ("devnet-mint-token: --address: " <>))
            pure
            (parseAddress address)
    keyHash <- case wallet of
        Addr _ (KeyHashObj hash) _ -> pure hash
        _ -> die "devnet-mint-token: --address is not the address of a key"
    reference <-
        maybe
            (die "devnet-mint-token: --tx-in is TXID#INDEX")
            pure
            (txInOf txIn)
    available <- number "--lovelace" lovelace
    minted <- number "--quantity" quantity
    networkMagic <- number "--network-magic" magic
    name <-
        either
            (const (die "devnet-mint-token: --asset-name is hex"))
            pure
            (B16.decode (BC.pack assetName))
    let script =
            fromNativeScript @ConwayEra
                (mkRequireSignature (coerceKeyRole keyHash))
        policy = PolicyID (hashScript @ConwayEra script)
        PolicyID (ScriptHash policyHash) = policy
        assets =
            MultiAsset
                ( Map.singleton
                    policy
                    (Map.singleton (AssetName (SBS.toShort name)) minted)
                )
        body =
            mkBasicTxBody
                & inputsTxBodyL .~ Set.singleton reference
                & outputsTxBodyL
                    .~ StrictSeq.singleton
                        (mkBasicTxOut wallet (MaryValue (Coin (available - fee)) assets))
                & feeTxBodyL .~ Coin fee
                & mintTxBodyL .~ assets
        tx =
            mkBasicTx body
                & witsTxL . scriptTxWitsL
                    .~ Map.singleton (hashScript @ConwayEra script) script
        bundle =
            Bundle
                { bundleCommand = "devnet-mint-token"
                , bundleNetworkMagic = fromInteger networkMagic
                , bundleStateToken = Nothing
                , bundleProducers = Nothing
                , bundleSigners = addressText wallet :| []
                , bundleTransactions =
                    BundleTransaction
                        { bundleTxIdentity = bodyIdentity tx
                        , bundleTxEnvelope = transactionEnvelope tx
                        , bundleTxDeadline = bodyDeadline tx
                        , bundleTxEffects =
                            [ T.pack
                                ( "test setup: mint "
                                    <> show minted
                                    <> " of "
                                    <> assetName
                                    <> " to "
                                    <> address
                                )
                            ]
                        }
                        :| []
                }
    BS.writeFile out (encodeBundle bundle)
    BC.putStrLn (B16.encode (hashToBytes policyHash))
  where
    pairs (name : value : rest) = (name, value) : pairs rest
    pairs _ = []
    number name text =
        maybe
            (die ("devnet-mint-token: " <> name <> " is a whole number"))
            pure
            (readMaybe text)

-- | @TXID#INDEX@ as the reference of an output.
txInOf :: String -> Maybe TxIn
txInOf text = do
    let (identity, rest) = break (== '#') text
    index <- readMaybe (drop 1 rest)
    bytes <- either (const Nothing) Just (B16.decode (BC.pack identity))
    hash <- hashFromBytes bytes
    pure (TxIn (TxId (unsafeMakeSafeHash hash)) (TxIx index))
