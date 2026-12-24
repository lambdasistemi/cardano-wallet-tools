{- |
Module      : Cardano.Wallet.Tools.Wallet.Signer
Description : Opening the signing key a command was given, on a network
License     : Apache-2.0

A signer source names a key file or a vault. Weighed against the network,
it becomes a place to read the key from, or the refusal of the
development passphrase. Read, it is a key that is known or a vault still
locked, its bytes accepted as a vault; unlocked, it is the key and what
it was made from. Nothing here prints or keeps a passphrase.
-}
module Cardano.Wallet.Tools.Wallet.Signer
    ( Resolved
    , resolveSigner
    , SignerRead (..)
    , readSigner
    , unlockSigner
    , openSigner
    , describeSigner
    ) where

import Cardano.Wallet.Tools.Cli.Vault (SignerUsed (..))
import Cardano.Wallet.Tools.Vault.CoreDump (forbidCoreDumps)
import Cardano.Wallet.Tools.Vault.File (renderOpeningRefusal)
import Cardano.Wallet.Tools.Vault.Passphrase
    ( openingPrompt
    , renderPassphraseRefusal
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( IdentitySelector (..)
    , OpenedKey (..)
    , parseSigningKeyEnvelope
    )
import Cardano.Wallet.Tools.Vault.Scrypt
    ( inspectVault
    , openVaultIdentity
    )
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( DevelopmentRefusal
    , ReadFrom
    , passphraseSourceFor
    , readOpeningPassphraseFrom
    )
import Cardano.Wallet.Tools.Wallet.Settings (SignerSource (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import System.IO.Error (tryIOError)

-- | A signer source weighed against a network.
data Resolved
    = KeyFile FilePath
    | Vault FilePath ReadFrom (Maybe IdentitySelector)

{- | The signer on a network: the refusal of the development variable
there, or what to open. Pure; nothing is read.
-}
resolveSigner
    :: Word32 -> SignerSource -> Either DevelopmentRefusal Resolved
resolveSigner magic = \case
    SignerKeyFile path -> Right (KeyFile path)
    SignerVault path choice identity ->
        (\from -> Vault path from identity)
            <$> passphraseSourceFor magic choice

-- | A signer as far as it reads without a passphrase.
data SignerRead
    = -- | the key of a key file, and the file
      KeyRead OpenedKey FilePath
    | -- | a locked vault: its path, where its passphrase is read, the
      --       identity asked for, and its bytes as they were judged
      VaultRead FilePath ReadFrom (Maybe IdentitySelector) ByteString

{- | Read the file of a signer: the key of a key file, or the bytes of a
vault, refused here when they do not show one. No passphrase is asked.
-}
readSigner :: Resolved -> IO (Either Text SignerRead)
readSigner = \case
    KeyFile path -> runExceptT $ do
        contents <- readBytes "signing key file" path
        key <-
            except . first (const (notAKey path)) $
                parseSigningKeyEnvelope contents
        pure (KeyRead (OpenedPlain key) path)
    Vault path from selector -> runExceptT $ do
        liftIO forbidCoreDumps
        vault <- readBytes "vault file" path
        except . first (renderOpeningRefusal path) $ inspectVault vault
        pure (VaultRead path from selector vault)
  where
    notAKey path = "not a payment signing key: " <> T.pack path
    readBytes what path =
        ExceptT . fmap (first (const (unreadable what path))) $
            tryIOError (BS.readFile path)
    unreadable what path = "cannot read the " <> what <> ": " <> T.pack path

{- | The key, and what it was made from. A vault asks its passphrase now,
a terminal with the prompt given, and opens the bytes that were read.
-}
unlockSigner
    :: Text -> SignerRead -> IO (Either Text (OpenedKey, SignerUsed))
unlockSigner prompt = \case
    KeyRead key path -> pure (Right (key, KeyFileUsed path))
    VaultRead path from selector vault -> runExceptT $ do
        passphrase <-
            ExceptT . fmap (first renderPassphraseRefusal) $
                readOpeningPassphraseFrom prompt from
        (key, identity) <-
            except . first (renderOpeningRefusal path) $
                openVaultIdentity selector passphrase vault
        pure (key, VaultUsed path identity)

-- | The key, and what it was made from; the refusal, rendered, otherwise.
openSigner :: Resolved -> IO (Either Text (OpenedKey, SignerUsed))
openSigner resolved =
    readSigner resolved
        >>= either (pure . Left) (unlockSigner openingPrompt)

{- | The signer a command says it used: the key file, or the vault and the
identity of it that signs, or that it holds none.
-}
describeSigner :: SignerUsed -> String
describeSigner = \case
    KeyFileUsed path -> "key file " <> path
    VaultUsed path Nothing -> "vault " <> path <> ", no identity"
    VaultUsed path (Just label) ->
        "vault " <> path <> ", identity " <> T.unpack label
