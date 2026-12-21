{- |
Module      : Cardano.Wallet.Tools.Ledger.Address
Description : Enterprise addresses of verification keys, as bech32
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The enterprise address of a payment verification key: the header byte
(@0x60@ on a test network, @0x61@ on mainnet) followed by the
blake2b-224 hash of the key, rendered as bech32 with the prefix
@addr_test@ or @addr@. Built by the ledger's own address type.
-}
module Cardano.Wallet.Tools.Ledger.Address
    ( enterpriseAddress
    , enterpriseAddr
    , keyHashOfVerificationKey
    , addressText
    , accountText
    , mainnetMagic
    , networkOfMagic
    ) where

import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , rawDeserialiseVerKeyDSIGN
    )
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , Addr (..)
    , serialiseAccountAddress
    , serialiseAddr
    )
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Keys (VKey (..), hashKey, unKeyHash)
import Codec.Binary.Bech32 qualified as Bech32
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word32)

-- | The network magic of mainnet; every other magic is a test network.
mainnetMagic :: Word32
mainnetMagic = 764824073

-- | The network a magic names: main for the mainnet magic, test for every other.
networkOfMagic :: Word32 -> Network
networkOfMagic magic
    | magic == mainnetMagic = Mainnet
    | otherwise = Testnet

{- | The enterprise address of a verification key of 32 bytes on the
network of the magic, or nothing when the bytes are no key.
-}
enterpriseAddr :: Word32 -> ByteString -> Maybe Addr
enterpriseAddr magic vkeyBytes = do
    key <- rawDeserialiseVerKeyDSIGN @Ed25519DSIGN vkeyBytes
    pure $
        Addr
            (networkOfMagic magic)
            (KeyHashObj (hashKey (VKey key)))
            StakeRefNull

-- | The same address as bech32 text.
enterpriseAddress :: Word32 -> ByteString -> Maybe Text
enterpriseAddress magic = fmap addressText . enterpriseAddr magic

-- | The 28 bytes of the key hash of a verification key.
keyHashOfVerificationKey :: ByteString -> Maybe ByteString
keyHashOfVerificationKey vkeyBytes = do
    key <- rawDeserialiseVerKeyDSIGN @Ed25519DSIGN vkeyBytes
    pure (hashToBytes (unKeyHash (hashKey (VKey key))))

{- | An address as bech32 text with the prefix of its network, or as
@byron:@ and hex for an address that bech32 does not spell.
-}
addressText :: Addr -> Text
addressText address = case address of
    Addr network _ _ ->
        bech32
            (case network of Mainnet -> "addr"; Testnet -> "addr_test")
            (serialiseAddr address)
    AddrBootstrap _ -> bech32 "addr" (serialiseAddr address)

{- | A reward account as bech32 text with the prefix of its network:
@stake@ on mainnet, @stake_test@ on a test network.
-}
accountText :: AccountAddress -> Text
accountText account@(AccountAddress network _) =
    bech32
        (case network of Mainnet -> "stake"; Testnet -> "stake_test")
        (serialiseAccountAddress account)

bech32 :: Text -> ByteString -> Text
bech32 prefix bytes = case Bech32.humanReadablePartFromText prefix of
    Right hrp ->
        Bech32.encodeLenient hrp (Bech32.dataPartFromBytes bytes)
    Left _ -> error "Ledger.Address: the prefix is not a bech32 prefix"
