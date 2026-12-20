{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.SignViewScripts
Description : Producers and oracles for the view of scripts, certificates and withdrawals
License     : Apache-2.0

Everything the specs of the scripts, certificates and withdrawals sections
compare against is obtained from a producer: scripts are built with the
ledger, their hashes are the ledger's own script hash, their sizes are the
bytes the ledger holds for them, credentials are built from raw bytes, and
a reward address is spelled by the bech32 library over the bytes the
ledger serialises it to. Nothing here calls the view under test.
-}
module Support.SignViewScripts
    ( -- * Scripts
      Language (..)
    , languageText
    , scriptOf
    , scriptHashBytes
    , scriptSizeOf
    , programBytes

      -- * Transactions
    , outputWithScript
    , withOutputs
    , withWitnessScripts
    , withCertificates
    , withWithdrawals

      -- * Credentials and targets
    , keyCredential
    , scriptCredential
    , credentialBytes
    , poolOf
    , poolRegistrationParams
    , accountOf
    , accountBech32

      -- * Text
    , strictlyVisible
    , unsafeChar

      -- * The recorded bundle of the scripts view
    , scriptsTransaction
    , scriptsBundleFile
    , scriptsGoldenFile
    , scriptsBundleValue
    ) where

import Cardano.Crypto.Hash
    ( Hash
    , HashAlgorithm
    , hashFromBytes
    , hashToBytes
    )
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr
    , Withdrawals (..)
    , serialiseAccountAddress
    )
import Cardano.Ledger.Api.Tx (bodyTxL, witsTxL)
import Cardano.Ledger.Api.Tx.Body
    ( certsTxBodyL
    , collateralReturnTxBodyL
    , outputsTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Cert (pattern RetirePoolTxCert)
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , mkBasicTxOut
    , referenceScriptTxOutL
    )
import Cardano.Ledger.Api.Tx.Wits (scriptTxWitsL)
import Cardano.Ledger.BaseTypes
    ( BoundedRational (boundRational)
    , EpochNo (..)
    , Network (Testnet)
    , StrictMaybe (..)
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Scripts
    ( AlonzoScript (..)
    , PlutusScript (..)
    )
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayTxCert (..)
    , Delegatee (..)
    )
import Cardano.Ledger.Core
    ( Script
    , TxCert
    , fromNativeScript
    , hashScript
    , originalBytesSize
    )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..), VRFVerKeyHash (..))
import Cardano.Ledger.Keys (KeyHash (..), KeyRole (..))
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.Plutus.Language (Plutus (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts (pattern RequireSignature)
import Cardano.Ledger.State (StakePoolParams (..))
import Codec.Binary.Bech32 qualified as Bech32
import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Char
    ( GeneralCategory (Format)
    , generalCategory
    , isControl
    )
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Lens.Micro ((&), (.~))
import Support.Ledger
import Support.Resolution (bundleJsonV1)
import System.FilePath ((</>))

-- * Scripts

-- | The language of a script, as the view says it.
data Language = Native | PlutusV1 | PlutusV2 | PlutusV3
    deriving stock (Eq, Show)

-- | How the view spells a language.
languageText :: Language -> String
languageText = \case
    Native -> "native"
    PlutusV1 -> "Plutus V1"
    PlutusV2 -> "Plutus V2"
    PlutusV3 -> "Plutus V3"

{- | A script of a language: a native script requiring the signature of the
key hash of the seed, a Plutus script whose program is the length given of
bytes of the seed.
-}
scriptOf :: Language -> Word8 -> Int -> Script ConwayEra
scriptOf language seed n = case language of
    Native ->
        fromNativeScript
            (RequireSignature (KeyHash (hashOf (BS.replicate 28 seed))))
    PlutusV1 -> PlutusScript (ConwayPlutusV1 (Plutus binary))
    PlutusV2 -> PlutusScript (ConwayPlutusV2 (Plutus binary))
    PlutusV3 -> PlutusScript (ConwayPlutusV3 (Plutus binary))
  where
    binary = PlutusBinary (SBS.toShort (programBytes seed n))

-- | The program of a Plutus script of the seed and length.
programBytes :: Word8 -> Int -> ByteString
programBytes seed n = BS.replicate n seed

-- | The hash of a script, as the ledger computes it.
scriptHashBytes :: Script ConwayEra -> ByteString
scriptHashBytes script = case hashScript @ConwayEra script of
    ScriptHash hash -> hashToBytes hash

-- | The size of a script as the ledger counts it for a reference script.
scriptSizeOf :: Script ConwayEra -> Int
scriptSizeOf = originalBytesSize

hashOf :: (HashAlgorithm h) => ByteString -> Hash h a
hashOf bytes =
    fromMaybe
        (error "Support.SignViewScripts: not a 28 byte hash")
        (hashFromBytes bytes)

-- * Transactions

-- | An output of the lovelace to the address, carrying the script as a reference.
outputWithScript
    :: Addr -> Integer -> Script ConwayEra -> TxOut ConwayEra
outputWithScript address lovelace script =
    mkBasicTxOut address (MaryValue (Coin lovelace) mempty)
        & referenceScriptTxOutL .~ SJust script

-- | The transaction with exactly the outputs given.
withOutputs :: [TxOut ConwayEra] -> ConwayTx -> ConwayTx
withOutputs outs tx =
    tx & bodyTxL . outputsTxBodyL .~ StrictSeq.fromList outs

-- | The transaction carrying exactly the scripts given in its witness set.
withWitnessScripts :: [Script ConwayEra] -> ConwayTx -> ConwayTx
withWitnessScripts scripts tx =
    tx
        & witsTxL . scriptTxWitsL
            .~ Map.fromList [(hashScript @ConwayEra s, s) | s <- scripts]

-- | The transaction with exactly the certificates given, in order.
withCertificates :: [TxCert ConwayEra] -> ConwayTx -> ConwayTx
withCertificates certs tx =
    tx & bodyTxL . certsTxBodyL .~ StrictSeq.fromList certs

-- | The transaction with exactly the withdrawals given.
withWithdrawals :: [(AccountAddress, Integer)] -> ConwayTx -> ConwayTx
withWithdrawals entries tx =
    tx
        & bodyTxL . withdrawalsTxBodyL
            .~ Withdrawals
                (Map.fromList [(a, Coin c) | (a, c) <- entries])

-- * Credentials and targets

-- | A credential of a role: a key hash of the 28 bytes of the seed.
keyCredential :: Word8 -> Credential r
keyCredential seed = KeyHashObj (KeyHash (hashOf (BS.replicate 28 seed)))

-- | A script credential, of the 28 bytes of the seed.
scriptCredential :: Word8 -> Credential r
scriptCredential seed =
    ScriptHashObj (ScriptHash (hashOf (BS.replicate 28 seed)))

-- | The 28 bytes of a credential.
credentialBytes :: Credential r -> ByteString
credentialBytes = \case
    KeyHashObj (KeyHash hash) -> hashToBytes hash
    ScriptHashObj (ScriptHash hash) -> hashToBytes hash

-- | The key hash of a pool, of the 28 bytes of the seed.
poolOf :: Word8 -> KeyHash r
poolOf seed = KeyHash (hashOf (BS.replicate 28 seed))

-- | The reward account of a stake credential on a test network.
accountOf :: Credential Staking -> AccountAddress
accountOf credential =
    AccountAddress Testnet (AccountId credential)

{- | A reward account as bech32 with the prefix of a test network, built
from the bytes the ledger serialises it to, by the bech32 library.
-}
accountBech32 :: AccountAddress -> Text
accountBech32 account =
    either (error . show) id $
        Bech32.encode
            ( either
                (error . show)
                id
                (Bech32.humanReadablePartFromText "stake_test")
            )
            (Bech32.dataPartFromBytes (serialiseAccountAddress account))

-- * The recorded bundle of the scripts view

{- | A transaction with an output that carries a Plutus V2 reference
script, another a Plutus V3 one, a collateral return that carries a
native one, two scripts in the witness set, certificates of several
kinds and two withdrawals.
-}
scriptsTransaction :: ConwayTx
scriptsTransaction =
    txOf (spendingBody fixedKey [funding 1] 5000)
        & withOutputs
            [ outputWithScript
                (addressOf fixedKey)
                5_000_000
                (scriptOf PlutusV2 0x21 120)
            , outputWithScript
                (addressOf strangerKey)
                6_000_000
                (scriptOf PlutusV3 0x22 200)
            , mkBasicTxOut (addressOf thirdKey) (MaryValue (Coin 7_000_000) mempty)
            ]
        & bodyTxL . collateralReturnTxBodyL
            .~ SJust
                ( outputWithScript
                    (addressOf fixedKey)
                    3_000_000
                    (scriptOf Native 0x23 0)
                )
        & withWitnessScripts
            [scriptOf PlutusV1 0x24 150, scriptOf Native 0x25 0]
        & withCertificates
            [ ConwayTxCertDeleg
                (ConwayRegCert (keyCredential 0x31) (SJust (Coin 2_000_000)))
            , ConwayTxCertDeleg
                (ConwayUnRegCert (scriptCredential 0x32) (SJust (Coin 2_000_000)))
            , ConwayTxCertDeleg
                ( ConwayDelegCert
                    (keyCredential 0x33)
                    (DelegStake (poolOf 0x34))
                )
            , RetirePoolTxCert (poolOf 0x35) (EpochNo 580)
            ]
        & withWithdrawals
            [ (accountOf (keyCredential 0x41), 1_500_000)
            , (accountOf (scriptCredential 0x42), 25_000_000)
            ]

-- | The recorded bundle of the transaction.
scriptsBundleFile :: FilePath
scriptsBundleFile =
    "test" </> "fixtures" </> "signer-view" </> "scripts-bundle.json"

-- | What @cwt sign@ wrote on standard error for the recorded bundle.
scriptsGoldenFile :: FilePath
scriptsGoldenFile =
    "test" </> "fixtures" </> "signer-view" </> "scripts-view.golden.txt"

-- | The bundle the recorded file holds, as the producer writes it.
scriptsBundleValue :: Value
scriptsBundleValue = bundleJsonV1 [scriptsTransaction]

{- | The parameters of a pool of the key hash, with nothing optional: no
owner, no relay, no metadata.
-}
poolRegistrationParams :: KeyHash StakePool -> StakePoolParams
poolRegistrationParams operator =
    StakePoolParams
        { sppId = operator
        , sppVrf = VRFVerKeyHash (hashOf (BS.replicate 32 0x88))
        , sppPledge = Coin 1_000_000_000
        , sppCost = Coin 340_000_000
        , sppMargin = fromMaybe (error "margin") (boundRational (1 % 40))
        , sppAccountAddress = accountOf (keyCredential 0x89)
        , sppOwners = Set.empty
        , sppRelays = StrictSeq.empty
        , sppMetadata = SNothing
        }

{- | A text with every control and format character replaced by a space,
the tab included: what a new line of the view may carry of a label. Written
here and not taken from the code under test.
-}
strictlyVisible :: Text -> Text
strictlyVisible = T.map $ \c -> if unsafeChar c then ' ' else c

-- | A control or format character, whatever it is, the tab included.
unsafeChar :: Char -> Bool
unsafeChar c = isControl c || generalCategory c == Format
