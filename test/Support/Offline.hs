{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.Offline
Description : Producers and oracles for the offline wallet verbs
License     : Apache-2.0

What the specs of @create@, @address@ and @sign@ compare against is
obtained from a producer here, never typed beside an assertion: the
identities and the transactions of a bundle from the bundle file read as
JSON and decoded by the ledger, the signature check from the signing
primitive over the ledger's own transaction id, an address from the
ledger's address serialisation and a bech32 encoder, a vault from the age
library and stock @age@. None of it calls the code under test, and none
of it asks a terminal: a passphrase is a file on descriptor 3 or a
variable.
-}
module Support.Offline
    ( -- * Fixtures
      singularBundle
    , singularKey
    , singularSecret
    , bundleTransactions'
    , BundleTx (..)
    , headOf
    , flipFirstIdentity
    , setMagic
    , dropStateToken
    , textStateToken

      -- * Passphrases and vaults
    , secretText
    , otherPassphrase
    , sendPassphrase
    , passphraseFile
    , skeyEnvelope
    , writeVaultOf
    , writeVaultFrom

      -- * Running the verbs
    , cwtWith
    , cwtOn
    , magicArgs

      -- * Witnesses
    , readWitnessFile
    , witnessVerifies
    , flipped

      -- * Addresses
    , expectedAddress
    , lovelaceOf
    , assetCountOf
    , outputsSeen
    ) where

import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , SignKeyDSIGN
    , rawDeserialiseSigDSIGN
    , rawDeserialiseVerKeyDSIGN
    , rawSerialiseSignKeyDSIGN
    , verifyDSIGN
    )
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (feeTxBodyL, outputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL, valueTxOutL)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Keys (VKey (..), hashKey)
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset (..))
import Cardano.Wallet.Tools.Sign (DetachedWitness (..))
import Codec.Binary.Bech32 qualified as Bech32
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap

import Data.Bifunctor (first)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32)
import Lens.Micro ((^.))
import Support.Ledger
    ( ConwayTx
    , identityOf
    , readBundleFixture
    , txFromCbor
    )
import Support.Vault (encryptAtFactor)
import Support.Wallet (Program (..), Run, invokeFull)
import System.FilePath ((</>))

-- * Fixtures

{- | The bundle Singular wrote for devnet magic 42, as bytes, and the
throwaway key that signs it.
-}
singularBundle, singularKey :: IO ByteString
singularBundle = readBundleFixture "singular-registry-create.json"
singularKey = readBundleFixture "singular-registry-create.skey"

-- | The 32 secret bytes of the Singular key fixture, read from its envelope.
singularSecret :: IO ByteString
singularSecret = do
    envelope <- singularKey
    case eitherDecodeStrict envelope of
        Right (Object o)
            | Just (String hex) <- KeyMap.lookup "cborHex" o
            , Right bytes <- B16.decode (TE.encodeUtf8 hex)
            , BS.take 2 bytes == BS.pack [0x58, 0x20] ->
                pure (BS.drop 2 bytes)
        other -> fail ("not a key envelope: " <> show other)

-- | A transaction of a bundle file as the file records it.
data BundleTx = BundleTx
    { btxIdentity :: ByteString
    -- ^ the recorded identity, decoded from its hex
    , btxCbor :: ByteString
    -- ^ the CBOR of the unsigned transaction, as the file's envelope holds it
    , btxTx :: ConwayTx
    -- ^ that CBOR, decoded by the ledger
    , btxEffects :: [Text]
    }

{- | The transactions of a bundle file, read from its JSON and decoded by
the ledger, in the file's order.
-}
bundleTransactions' :: ByteString -> IO [BundleTx]
bundleTransactions' bytes = case eitherDecodeStrict bytes of
    Right (Object o)
        | Just (Array txs) <- KeyMap.lookup "transactions" o ->
            traverse one (toList txs)
    other ->
        fail
            ("not a bundle: " <> show (first show (other :: Either String Value)))
  where
    one = \case
        Object t
            | Just (String identity) <- KeyMap.lookup "identity" t
            , Just (Object envelope) <- KeyMap.lookup "envelope" t
            , Just (String hex) <- KeyMap.lookup "cborHex" envelope -> do
                identityBytes <-
                    either fail pure (B16.decode (TE.encodeUtf8 identity))
                cbor <- either fail pure (B16.decode (TE.encodeUtf8 hex))
                let effects = case KeyMap.lookup "effects" t of
                        Just (Array es) -> [e | String e <- toList es]
                        _ -> []
                pure (BundleTx identityBytes cbor (txFromCbor cbor) effects)
        other -> fail ("not a bundle transaction: " <> show other)

-- * Passphrases and vaults

-- | The passphrase of the vaults the specs make.
secretText :: ByteString
secretText = "quince-harbour-5917 lantern"

-- | A passphrase that seals a vault whose signer gives another.
otherPassphrase :: ByteString
otherPassphrase = "marmot-vellum-2684 juniper"

-- | The passphrase of the wallet the send specs make.
sendPassphrase :: String
sendPassphrase = "sorrel-ferry-8043 mosaic"

-- | A file holding the passphrase and a line ending, to give as descriptor 3.
passphraseFile :: FilePath -> ByteString -> IO FilePath
passphraseFile dir secret = do
    let path = dir </> "passphrase"
    BS.writeFile path (secret <> "\n")
    pure path

{- | A signing key as an envelope in Singular's spelling, the plaintext
Singular seals into a vault.
-}
skeyEnvelope :: SignKeyDSIGN Ed25519DSIGN -> ByteString
skeyEnvelope key =
    "{\"type\":\"PaymentSigningKeyShelley_ed25519\",\"description\":\"Signing key for a singular wallet vault\",\"cborHex\":\"5820"
        <> B16.encode (rawSerialiseSignKeyDSIGN key)
        <> "\"}"

-- | A vault at the path, sealed with the passphrase, of the plaintext.
writeVaultFrom :: FilePath -> ByteString -> ByteString -> IO ()
writeVaultFrom path secret plaintext =
    encryptAtFactor 10 secret plaintext >>= BS.writeFile path

-- | A vault of the key, as Singular writes one, at the path.
writeVaultOf :: FilePath -> SignKeyDSIGN Ed25519DSIGN -> IO ()
writeVaultOf path key = writeVaultFrom path secretText (skeyEnvelope key)

-- * Running the verbs

{- | @cwt@ with variables added and the passphrase file as descriptor 3,
and nothing on standard input.
-}
cwtWith :: [(String, String)] -> FilePath -> [String] -> IO Run
cwtWith added descriptorFile args =
    invokeFull Cwt added descriptorFile args ""

-- | @cwt@ with a passphrase file made for the run, and no extra variable.
cwtOn :: FilePath -> [String] -> IO Run
cwtOn dir args = do
    secret <- passphraseFile dir secretText
    cwtWith [] secret args

-- | The flag of a network magic.
magicArgs :: Word32 -> [String]
magicArgs n = ["--network-magic", show n]

-- * Witnesses

{- | The witness a file holds, read without the code under test: the
envelope's three fields, and a CBOR array of the key and the signature
byte for byte.
-}
readWitnessFile :: FilePath -> IO (Either String DetachedWitness)
readWitnessFile path = do
    bytes <- BS.readFile path
    pure $ case eitherDecodeStrict bytes of
        Right (Object o)
            | Just (String kind) <- KeyMap.lookup "type" o
            , Just (String description) <- KeyMap.lookup "description" o
            , Just (String hex) <- KeyMap.lookup "cborHex" o ->
                if kind /= "TxWitness ConwayEra"
                    then Left ("type " <> T.unpack kind)
                    else
                        if description /= "Key Witness ShelleyEra"
                            then Left ("description " <> T.unpack description)
                            else rawPair =<< first show (B16.decode (TE.encodeUtf8 hex))
        other ->
            Left
                ( "not an envelope: "
                    <> show (first show (other :: Either String Value))
                )
  where
    rawPair cbor = case BS.unpack (BS.take 3 cbor) of
        [0x82, 0x58, 0x20]
            | BS.length cbor == 3 + 32 + 2 + 64
            , BS.take 2 (BS.drop 35 cbor) == BS.pack [0x58, 0x40] ->
                Right
                    DetachedWitness
                        { detachedWitnessVKey = BS.take 32 (BS.drop 3 cbor)
                        , detachedWitnessSignature = BS.drop 37 cbor
                        }
        _ ->
            Left
                ("not a raw [vkey, signature] pair: " <> BC.unpack (B16.encode cbor))

{- | Whether the witness verifies against the body hash of the transaction,
the ledger's own transaction id, by the signing primitive.
-}
witnessVerifies :: ConwayTx -> DetachedWitness -> Bool
witnessVerifies tx witness =
    case ( rawDeserialiseVerKeyDSIGN @Ed25519DSIGN (detachedWitnessVKey witness)
         , rawDeserialiseSigDSIGN (detachedWitnessSignature witness)
         ) of
        (Just vkey, Just signature) ->
            verifyDSIGN () vkey (identityOf tx) signature == Right ()
        _ -> False

-- | A witness with the last bit of its signature flipped.
flipped :: DetachedWitness -> DetachedWitness
flipped witness =
    witness
        { detachedWitnessSignature =
            BS.init sig <> BS.singleton (BS.last sig `xor` 1)
        }
  where
    sig = detachedWitnessSignature witness

-- * Addresses

{- | The enterprise address of a verification key on a network, from the
ledger's own address construction and a bech32 encoder.
-}
expectedAddress :: Word32 -> ByteString -> Text
expectedAddress networkMagic vkeyBytes =
    either (error . ("Support.Offline: " <>)) id $ do
        vk <-
            maybe
                (Left "not a verification key")
                Right
                (rawDeserialiseVerKeyDSIGN @Ed25519DSIGN vkeyBytes)
        let (network, prefix)
                | networkMagic == 764824073 = (Mainnet, "addr")
                | otherwise = (Testnet, "addr_test")
            address =
                Addr
                    network
                    (KeyHashObj (hashKey (VKey vk)))
                    StakeRefNull
        hrp <- first show (Bech32.humanReadablePartFromText prefix)
        first
            show
            (Bech32.encode hrp (Bech32.dataPartFromBytes (serialiseAddr address)))

-- | The lovelace of an output.
lovelaceOf :: TxOut ConwayEra -> Integer
lovelaceOf out = case out ^. valueTxOutL of MaryValue (Coin n) _ -> n

-- | The number of distinct assets an output carries.
assetCountOf :: TxOut ConwayEra -> Int
assetCountOf out = case out ^. valueTxOutL of
    MaryValue _ (MultiAsset m) ->
        sum (map Map.size (Map.elems m))

{- | What a transaction's body pays, from the ledger's decoding of it: the
fee and, for each output in order, the address as bech32 text, the
lovelace and the number of assets.
-}
outputsSeen :: ConwayTx -> (Integer, [(Text, Integer, Int)])
outputsSeen tx =
    ( case body ^. feeTxBodyL of Coin n -> n
    , [ ( bech32 (serialiseAddr (out ^. addrTxOutL))
        , lovelaceOf out
        , assetCountOf out
        )
      | out <- toList (body ^. outputsTxBodyL)
      ]
    )
  where
    body = tx ^. bodyTxL
    bech32 bytes =
        either (error . show) id $ do
            hrp <- first show (Bech32.humanReadablePartFromText (prefixOf bytes))
            pure (Bech32.encodeLenient hrp (Bech32.dataPartFromBytes bytes))
    prefixOf bytes
        | BS.head bytes `mod` 2 == 1 = "addr"
        | otherwise = "addr_test"

-- * Changes to a bundle's JSON

-- | The first transaction's recorded identity with its last digit changed.
flipFirstIdentity :: KeyMap Value -> KeyMap Value
flipFirstIdentity = adjustField firstOf "transactions"
  where
    firstOf = \case
        Array txs -> Array (V.imap (\i t -> if i == 0 then change t else t) txs)
        other -> other
    change = \case
        Object t -> Object (adjustField flipDigit "identity" t)
        other -> other
    flipDigit = \case
        String s -> String (T.init s <> (if T.last s == '0' then "1" else "0"))
        other -> other

-- | The network magic of the bundle, replaced.
setMagic :: Word32 -> KeyMap Value -> KeyMap Value
setMagic n = KeyMap.insert "networkMagic" (Number (fromIntegral n))

-- | The state token removed.
dropStateToken :: KeyMap Value -> KeyMap Value
dropStateToken = KeyMap.delete "stateToken"

-- | The state token set to some text.
textStateToken :: KeyMap Value -> KeyMap Value
textStateToken = KeyMap.insert "stateToken" (String "{\"opaque\": 1}")

-- | A field of an object changed, when it is there.
adjustField :: (Value -> Value) -> Key -> KeyMap Value -> KeyMap Value
adjustField change name object' = case KeyMap.lookup name object' of
    Just value -> KeyMap.insert name (change value) object'
    Nothing -> object'

-- | The first of a list the spec knows is not empty.
headOf :: [a] -> a
headOf = \case
    x : _ -> x
    [] -> error "Support.Offline.headOf: the list is empty"
