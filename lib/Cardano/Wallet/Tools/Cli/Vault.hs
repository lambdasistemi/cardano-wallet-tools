{- |
Module      : Cardano.Wallet.Tools.Cli.Vault
Description : The vault commands of cwt: what they ask for, and their handlers
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

What the vault commands of the wallet tree ask for and do: where a
signing key comes from for @sign-tx@, and the handler behind @seal@. The passphrase
comes from the terminal or from an inherited descriptor
(@--passphrase-fd N@) and from nowhere else.
-}
module Cardano.Wallet.Tools.Cli.Vault
    ( -- * Signing key source
      SigningKeySource (..)
    , SignerUsed (..)
    , loadSignerFromSource
    , loadKeyUsed

      -- * Sealing
    , VaultSealOptions (..)
    , runVaultSeal
    ) where

import Cardano.Wallet.Tools.Sign (Signer)
import Cardano.Wallet.Tools.Vault.CoreDump (forbidCoreDumps)
import Cardano.Wallet.Tools.Vault.File
    ( VaultRefusal (..)
    , createVaultFile
    , renderOpeningRefusal
    , renderVaultRefusal
    )
import Cardano.Wallet.Tools.Vault.Passphrase
    ( Confirmation (..)
    , PassphraseSource (..)
    , readPassphrase
    , renderPassphraseRefusal
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( IdentitySelector (..)
    , OpenedKey (..)
    , parseSigningKeyEnvelope
    , signerFromKey
    )
import Cardano.Wallet.Tools.Vault.Scrypt
    ( inspectVault
    , openVaultIdentity
    , sealVault
    )
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Crypto.Age.Scrypt (WorkFactor)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import System.IO.Error (tryIOError)

-- | Where @cwt sign@ takes its signing key from.
data SigningKeySource
    = -- | a plaintext @cardano-cli@ signing-key envelope file
      PlaintextKey FilePath
    | -- | a vault file, its passphrase source, an optional identity
      VaultKey FilePath PassphraseSource (Maybe IdentitySelector)
    deriving stock (Eq, Show)

-- | What @cwt vault seal@ was asked to do.
data VaultSealOptions = VaultSealOptions
    { sealKeyPath :: FilePath
    -- ^ the plaintext signing key to seal
    , sealOutPath :: FilePath
    -- ^ the vault file to create, which must not exist
    , sealPassphrase :: PassphraseSource
    -- ^ where the passphrase comes from
    , sealWorkFactor :: WorkFactor
    -- ^ the scrypt work factor recorded in the vault
    }
    deriving stock (Eq, Show)

{- | Seal the key file into a new vault file; the refusal, rendered, on
failure. The key is read and checked, and the passphrase asked twice on a
terminal, before the vault file is created.
-}
runVaultSeal :: VaultSealOptions -> IO (Either Text ())
runVaultSeal options = runExceptT $ do
    keyFile <- readBytes "signing key file" (sealKeyPath options)
    key <-
        except . first (const notAKey) $
            parseSigningKeyEnvelope keyFile
    passphrase <-
        ExceptT . fmap (first renderPassphraseRefusal) $
            readPassphrase AskTwice (sealPassphrase options)
    vault <-
        ExceptT . fmap (first (const notWritten)) $
            sealVault (sealWorkFactor options) passphrase key
    ExceptT . fmap (first renderVaultRefusal) $
        createVaultFile (sealOutPath options) vault
  where
    notAKey =
        "seal input is not a signing key: " <> T.pack (sealKeyPath options)
    notWritten = renderVaultRefusal (VaultNotWritten (sealOutPath options))

{- | What a signer was made from, as it was really used: the key file, or
the vault and the identity that signs in it, which is none for a vault
that holds one key.
-}
data SignerUsed
    = KeyFileUsed FilePath
    | VaultUsed FilePath (Maybe Text)
    deriving stock (Eq, Show)

-- | The signer for the source; the refusal, rendered, on failure.
loadSignerFromSource
    :: SigningKeySource -> IO (Either Text (Signer IO))
loadSignerFromSource =
    fmap (fmap (signerFromKey . fst)) . loadKeyUsed

{- | The key for the source, and what it was made from. A vault that
holds one key refuses an identity that is chosen in it: an option that
would change nothing is not taken as given.
-}
loadKeyUsed
    :: SigningKeySource -> IO (Either Text (OpenedKey, SignerUsed))
loadKeyUsed = \case
    PlaintextKey path -> runExceptT $ do
        keyFile <- readBytes "signing key file" path
        key <-
            except . first (const (notAKey path)) $
                parseSigningKeyEnvelope keyFile
        pure (OpenedPlain key, KeyFileUsed path)
    VaultKey path source selector -> runExceptT $ do
        liftIO forbidCoreDumps
        vault <- readBytes "vault file" path
        except . first (renderOpeningRefusal path) $ inspectVault vault
        passphrase <-
            ExceptT . fmap (first renderPassphraseRefusal) $
                readPassphrase AskOnce source
        (key, identity) <-
            except . first (renderOpeningRefusal path) $
                openVaultIdentity selector passphrase vault
        pure (key, VaultUsed path identity)
  where
    notAKey path = "not a payment signing key: " <> T.pack path

-- | A file's bytes, or the line saying what could not be read.
readBytes :: Text -> FilePath -> ExceptT Text IO ByteString
readBytes what path =
    ExceptT . fmap (first (const unreadable)) $
        tryIOError (BS.readFile path)
  where
    unreadable = "cannot read the " <> what <> ": " <> T.pack path
