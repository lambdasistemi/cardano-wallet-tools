{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.SignTx
Description : @sign-tx@: one witness for the transaction on standard input
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

Attach a verification-key witness to the transaction on standard input.
The command reads nothing else, so the one role it can prove for the key
it opened is that the key's hash is among the body's required signers.
The key signs when it is, and when the operator says on the command line
to sign with a key that is not (@--allow-unlisted-key@); an expected key
hash (@--expected-key-hash@) must be the hash of the key that was opened.
Both flags are command-line only: no variable and no configuration key
sets either, so a configuration cannot switch the guard off.
-}
module Cardano.Wallet.Tools.Wallet.Command.SignTx
    ( SignTxOptions (..)
    , SignTxDecision (..)
    , signTxParser
    , decideSignTx
    , runSignTx
    ) where

import Cardano.Wallet.Tools.Cli.Vault
    ( SigningKeySource
    , loadKeyUsed
    )
import Cardano.Wallet.Tools.Ledger.Address (keyHashOfVerificationKey)
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Cardano.Wallet.Tools.Ledger.RequiredSigners
    ( requiredSignerHashes
    )
import Cardano.Wallet.Tools.Sign
    ( attachWitnesses
    , signTxBody
    , transactionBodyBytes
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( signerFromKey
    , verificationKey
    )
import Cardano.Wallet.Tools.Wallet.Settings (signingKeySourceParser)
import Cardano.Wallet.Tools.Wallet.Signer (describeSigner)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , throwE
    )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isAscii, isHexDigit)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import OptEnvConf
    ( Parser
    , eitherReader
    , example
    , help
    , long
    , metavar
    , option
    , optional
    , reader
    , setting
    , switch
    , value
    )
import System.IO (hPutStrLn, stderr)

-- | What @sign-tx@ reads from its command line.
data SignTxOptions = SignTxOptions
    { signTxKey :: SigningKeySource
    -- ^ where the signing key comes from
    , signTxExpectedKeyHash :: Maybe ByteString
    -- ^ the 28 bytes of the key hash the operator expects the key to have
    , signTxAllowUnlistedKey :: Bool
    -- ^ sign with a key that is not a required signer of the transaction
    }
    deriving stock (Eq, Show)

-- | What the command does with the key it opened.
data SignTxDecision
    = -- | the key is a required signer
      SignPlainly
    | -- | the key is not a required signer and the operator said to sign
      SignAcknowledged
    | -- | the expected hash and the key's hash differ
      RefuseMismatch ByteString ByteString
    | -- | the key is not a required signer and the operator did not say to sign
      RefuseUnlisted ByteString
    deriving stock (Eq, Show)

-- | The key source of @sign-tx@, then its two flags.
signTxParser :: Parser SignTxOptions
signTxParser =
    SignTxOptions
        <$> signingKeySourceParser
        <*> optional
            ( setting
                [ option
                , long "expected-key-hash"
                , reader (eitherReader keyHashReader)
                , metavar "HASH"
                , help
                    "Refuse to sign unless the key opened has this key hash (56 hexadecimal characters); a flag only, no variable or configuration key sets it"
                , example "f3af2802b3df828e7b2f2c60d6d63cd0d0697dee1d551c6a7087a826"
                ]
            )
        <*> setting
            [ switch True
            , long "allow-unlisted-key"
            , value False
            , help
                "Sign with a key that is not a required signer of the transaction, which is refused otherwise, and say so on standard error; a flag only, no variable or configuration key sets it"
            ]

keyHashReader :: String -> Either String ByteString
keyHashReader text =
    case B16.decode (BS8.pack text) of
        Right bytes
            | all isAsciiHexDigit text, BS.length bytes == 28 -> Right bytes
        _ -> Left "a key hash is 56 hexadecimal characters (28 bytes)"
  where
    isAsciiHexDigit c = isAscii c && isHexDigit c

{- | The decision for an expected key hash, the override, the hash of the
key and the transaction's required signers. A mismatch wins over every
other input; the override reaches only a key that is not a required signer.
-}
decideSignTx
    :: Maybe ByteString
    -> Bool
    -> ByteString
    -> Set ByteString
    -> SignTxDecision
decideSignTx expected allow keyHash signers
    | Just wanted <- expected
    , wanted /= keyHash =
        RefuseMismatch wanted keyHash
    | keyHash `Set.member` signers = SignPlainly
    | allow = SignAcknowledged
    | otherwise = RefuseUnlisted keyHash

{- | The transaction on standard input, signed, on standard output; or what
refused it. The signer is announced once a witness is going to be made,
and for input that cannot be read, which refuses after the announcement.
-}
runSignTx :: String -> SignTxOptions -> ExceptT String IO ()
runSignTx label options = do
    (key, used) <-
        ExceptT (first T.unpack <$> loadKeyUsed (signTxKey options))
    let announce =
            liftIO . hPutStrLn stderr $
                label <> ": signing with " <> describeSigner used
        unreadable refusal = announce >> throwE refusal
    hex <- liftIO BS.getContents
    txBytes <-
        either (unreadable . ("invalid CBOR hex: " <>)) pure $
            B16.decode (BS.dropWhileEnd blank hex)
    body <-
        either (unreadable . ("cannot extract tx body: " <>) . show) pure $
            transactionBodyBytes txBytes
    signers <-
        except . first ("cannot read the required signers: " <>) $
            requiredSignerHashes txBytes
    keyHash <-
        maybe (throwE "the verification key is not a key") pure $
            keyHashOfVerificationKey (verificationKey key)
    case decideSignTx
        (signTxExpectedKeyHash options)
        (signTxAllowUnlistedKey options)
        keyHash
        signers of
        RefuseMismatch wanted opened ->
            throwE $
                "the key opened has the key hash "
                    <> hexText opened
                    <> ", not the expected "
                    <> hexText wanted
        RefuseUnlisted opened ->
            throwE $
                "the key with the key hash "
                    <> hexText opened
                    <> " is not a required signer of the transaction: add --allow-unlisted-key to sign with it anyway"
        SignPlainly -> announce
        SignAcknowledged -> do
            announce
            liftIO . hPutStrLn stderr $
                label
                    <> ": the key with the key hash "
                    <> hexText keyHash
                    <> " is not a required signer of the transaction, and signs because of --allow-unlisted-key"
    witness <- liftIO (signTxBody (signerFromKey key) body)
    signed <-
        except . first (("cannot attach witness: " <>) . show) $
            attachWitnesses [witness] txBytes
    liftIO (BS.putStr (B16.encode signed))
  where
    blank c = c == 10 || c == 13 || c == 32
