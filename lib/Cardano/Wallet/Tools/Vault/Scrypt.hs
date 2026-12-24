{- |
Module      : Cardano.Wallet.Tools.Vault.Scrypt
Description : The passphrase vault: one binary age file, one scrypt stanza
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A vault of this kind is one binary age file whose only recipient is a
passphrase (scrypt). 'sealVault' records exactly the work factor it is
given; 'openVault' refuses a vault whose factor exceeds
'vaultWorkFactorCap'.

Calculations are values: 'inspectVault' and 'openVault' are pure, and
'sealVault' declares the one effect it has, drawing the salt.
-}
module Cardano.Wallet.Tools.Vault.Scrypt
    ( vaultWorkFactorCap
    , sealVault
    , inspectVault
    , openVault
    , openVaultIdentity
    ) where

import Cardano.Wallet.Tools.Vault.File
    ( VaultRefusal (..)
    , VaultUnopened (..)
    )
import Cardano.Wallet.Tools.Vault.Passphrase
    ( Passphrase
    , passphraseBytes
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( IdentitySelector
    , OpenedKey
    , PaymentSigningKey
    , VaultPayloadRefusal (..)
    , decodeVaultPayloadIdentity
    , encodeV1Payload
    )
import Control.Monad.Trans.Except (runExceptT)
import Crypto.Age.Buffered qualified as Age
import Crypto.Age.Conduit qualified as Age
import Crypto.Age.Header (Header (..), headerParser)
import Crypto.Age.Identity (Identity (..), ScryptIdentity (..))
import Crypto.Age.Recipient (Recipients (..), ScryptRecipient (..))
import Crypto.Age.Recipient.Stanza
    ( ScryptRecipientStanza (..)
    , toScryptRecipientStanza
    )
import Crypto.Age.Scrypt
    ( WorkFactor
    , bytesToSalt
    , mkWorkFactor
    , unWorkFactor
    )
import Crypto.Age.Scrypt qualified as Scrypt (Passphrase (..))
import Crypto.Random (getRandomBytes)
import Data.Attoparsec.ByteString (parseOnly)
import Data.Bifunctor (first)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

{- | The greatest scrypt work factor the CLI seals with and every
opening accepts: 18.
-}
vaultWorkFactorCap :: WorkFactor
vaultWorkFactorCap = case mkWorkFactor 18 of
    Just factor -> factor
    Nothing -> error "Vault.Scrypt.vaultWorkFactorCap: 18 is out of range"

{- | Seal a key into vault bytes: binary age, exactly one scrypt stanza
at the given work factor, v1 plaintext. Effect: the random salt.
-}
sealVault
    :: WorkFactor
    -> Passphrase
    -> PaymentSigningKey
    -> IO (Either VaultRefusal ByteString)
sealVault workFactor passphrase key = do
    saltBytes <- getRandomBytes 16
    case bytesToSalt saltBytes of
        Nothing -> pure (Left (VaultNotWritten "the vault salt could not be made"))
        Just salt -> do
            sealed <-
                runExceptT $
                    Age.encrypt
                        ( RecipientsScrypt
                            ScryptRecipient
                                { srPassphrase =
                                    Scrypt.Passphrase
                                        (BA.convert (passphraseBytes passphrase))
                                , srSalt = salt
                                , srWorkFactor = workFactor
                                }
                        )
                        (encodeV1Payload key)
            pure $
                either
                    (const (Left (VaultNotWritten "the seal failed")))
                    Right
                    sealed

{- | What a vault's bytes show without a passphrase: the header of an age
file with one scrypt stanza and no other recipient, at a work factor
within 'vaultWorkFactorCap'. The refusal otherwise.
-}
inspectVault :: ByteString -> Either VaultRefusal ()
inspectVault vaultBytes = case parseOnly headerParser vaultBytes of
    Right Header{hStanzas = stanza :| []}
        | Right scrypt <- toScryptRecipientStanza stanza ->
            within (unWorkFactor (srsWorkFactor scrypt))
    _ -> Left (VaultNotOpened VaultNotAVault)
  where
    limit = unWorkFactor vaultWorkFactorCap
    within factor
        | factor > limit =
            Left (VaultNotOpened (VaultWorkFactorAbove factor limit))
        | otherwise = Right ()

{- | Open vault bytes with a passphrase: the signing key, or why the
vault did not open.
-}
openVault
    :: Maybe IdentitySelector
    -> Passphrase
    -> ByteString
    -> Either VaultRefusal OpenedKey
openVault selector passphrase =
    fmap fst . openVaultIdentity selector passphrase

{- | Open vault bytes as 'openVault' does, with the label of the identity
that was taken: none for a vault that holds one key.
-}
openVaultIdentity
    :: Maybe IdentitySelector
    -> Passphrase
    -> ByteString
    -> Either VaultRefusal (OpenedKey, Maybe Text)
openVaultIdentity selector passphrase vaultBytes = do
    inspectVault vaultBytes
    plaintext <-
        first (VaultNotOpened . unopenedBy) $
            Age.decrypt identities vaultBytes
    case decodeVaultPayloadIdentity selector plaintext of
        Right key -> Right key
        Left PayloadNotASigningKey -> Left (VaultNotOpened VaultHoldsNoKey)
        Left refusal -> Left (VaultPayloadRefused refusal)
  where
    identities :: NonEmpty Identity
    identities =
        IdentityScrypt
            ScryptIdentity
                { siPassphrase =
                    Scrypt.Passphrase
                        (BA.convert (passphraseBytes passphrase))
                , siMaxWorkFactor = vaultWorkFactorCap
                }
            :| []

{- | What an error of the age library says of the vault. The header MAC
and the payload are checked only after the passphrase unwrapped the file
key; every other error comes before that.
-}
unopenedBy :: Age.DecryptError -> VaultUnopened
unopenedBy = \case
    Age.DecryptInvalidHeaderMacError{} -> VaultDamaged
    Age.DecryptDecryptPayloadError{} -> VaultDamaged
    Age.DecryptNoMatchingRecipientError -> VaultPassphraseDoesNotOpen
    Age.DecryptUnwrapStanzaError{} -> VaultPassphraseDoesNotOpen
    Age.DecryptHeaderParseError{} -> VaultNotAVault
    Age.DecryptScryptStanzaNotAloneError -> VaultNotAVault
