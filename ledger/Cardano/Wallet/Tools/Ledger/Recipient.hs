{- |
Module      : Cardano.Wallet.Tools.Ledger.Recipient
Description : How a person writes who is paid and how much: the notation of one recipient
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

One recipient is one line of words: an address, an amount of ada with up
to six decimals or of lovelace, and any tokens, each as @+ QUANTITY
POLICY.NAME@ with the policy and the name in hex, the value notation of
@cardano-cli@:

> addr_test1v... 2.5 ada
> addr_test1v... 2 ada + 5 1a2b...c3.746f6b656e + 1 1a2b...c3

The address must be a bech32 address whose prefix is that of its network
and whose payment credential is a key: a payment to a script can lock the
funds for ever and is refused. Everything is read before anything is
asked of the chain. Pure.
-}
module Cardano.Wallet.Tools.Ledger.Recipient
    ( parseRecipient
    , parseAddress
    ) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr (..), decodeAddrEither)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Wallet.Tools.Ledger.Payment (Recipient (..))
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Short qualified as SBS
import Data.Char (isDigit, isHexDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

{- | The recipient a line says, or why it says none. The reason names what
is wrong and not the line, which the caller names.
-}
parseRecipient :: String -> Either String Recipient
parseRecipient line = case words line of
    [] -> Left "it is empty"
    [_] -> Left "the amount and its unit are missing"
    [_, _] -> Left "the unit of the amount is missing: ada or lovelace"
    address : amount : unit : tokens -> do
        recipient <- parseAddress address
        lovelace <- amountOf unit amount
        assets <- tokensOf tokens
        when (lovelace == 0 && Map.null assets) $
            Left "there is nothing to send"
        pure
            Recipient
                { recipientAddress = recipient
                , recipientValue = MaryValue (Coin lovelace) (MultiAsset assets)
                }

{- | A bech32 address of a key, with the prefix of its network: the address
of a recipient, or of the wallet that pays.
-}
parseAddress :: String -> Either String Addr
parseAddress text = do
    (prefix, payload) <-
        first
            (const "it does not start with a bech32 address")
            (Bech32.decodeLenient (T.pack text))
    bytes <-
        maybe
            (Left "it does not start with an address")
            Right
            (Bech32.dataPartToBytes payload)
    address <-
        first
            (const "it does not start with an address")
            (decodeAddrEither bytes)
    case address of
        AddrBootstrap _ -> Left "a Byron address is not supported"
        Addr _ (ScriptHashObj _) _ ->
            Left
                "the address is a script's: no key signs for it, and paying one without a datum can lock the funds for ever"
        Addr network (KeyHashObj _) _ -> do
            unless (Bech32.humanReadablePartToText prefix == expected network) $
                Left "the prefix of the address is not that of its network"
            pure address
  where
    expected = \case
        Mainnet -> "addr"
        Testnet -> "addr_test"

-- | The lovelace of an amount in a unit.
amountOf :: String -> String -> Either String Integer
amountOf unit amount = case unit of
    "lovelace"
        | wholeNumber amount -> Right (read amount)
        | otherwise -> Left (notANumber ++ ": lovelace are whole")
    "ada" -> case break (== '.') amount of
        (whole, "")
            | wholeNumber whole -> Right (read whole * 1000000)
        (whole, '.' : decimals)
            | wholeNumber whole
            , wholeNumber decimals ->
                if length decimals > 6
                    then Left "ada has at most six decimals"
                    else
                        Right
                            ( read whole * 1000000
                                + read (decimals <> replicate (6 - length decimals) '0')
                            )
        _ -> Left notANumber
    _ ->
        Left
            ("the unit " <> show unit <> " is neither ada nor lovelace")
  where
    notANumber = "the amount " <> show amount <> " is not a number"

-- | Digits, and at least one.
wholeNumber :: String -> Bool
wholeNumber text = not (null text) && all isDigit text

-- | Each @+ QUANTITY POLICY.NAME@, the quantities of one token added.
tokensOf
    :: [String] -> Either String (Map PolicyID (Map AssetName Integer))
tokensOf = go Map.empty
  where
    go held = \case
        [] -> Right held
        "+" : quantity : asset : rest -> do
            amount <- quantityOf quantity
            (policy, name) <- assetOf asset
            go
                ( Map.insertWith
                    (Map.unionWith (+))
                    policy
                    (Map.singleton name amount)
                    held
                )
                rest
        "+" : _ ->
            Left "a + must be followed by a quantity and POLICY.NAME"
        word : _ ->
            Left
                ("a token comes after a +, and " <> show word <> " does not")

quantityOf :: String -> Either String Integer
quantityOf text
    | wholeNumber text && read text > (0 :: Integer) = Right (read text)
    | otherwise =
        Left
            ("the quantity " <> show text <> " is not a positive whole number")

-- | A token as @POLICY@ or @POLICY.NAME@, both in hex, the policy of 28 bytes.
assetOf :: String -> Either String (PolicyID, AssetName)
assetOf text = do
    policyBytes <- hexOf "the policy" policyText
    policy <-
        maybe
            (Left "the policy is not 28 bytes of hex")
            (Right . PolicyID . ScriptHash)
            (hashFromBytes policyBytes)
    nameBytes <- hexOf "the asset name" nameText
    when (length nameText > 64) $
        Left "the asset name is longer than 32 bytes"
    pure (policy, AssetName (SBS.toShort nameBytes))
  where
    (policyText, rest) = break (== '.') text
    nameText = drop 1 rest
    hexOf what hex
        | all isHexDigit hex =
            first
                (const (what <> " " <> show hex <> " is not hex"))
                (B16.decode (BC.pack hex))
        | otherwise = Left (what <> " " <> show hex <> " is not hex")
