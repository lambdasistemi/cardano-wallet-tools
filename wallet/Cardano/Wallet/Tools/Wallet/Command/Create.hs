{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Create
Description : @create@: a new key in a new vault, and its address
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.Create
    ( CreateOptions (..)
    , createParser
    , runCreate
    ) where

import Cardano.Wallet.Tools.Ledger.Address (enterpriseAddress)
import Cardano.Wallet.Tools.Vault.File
    ( VaultRefusal (..)
    , createVaultFile
    , renderVaultRefusal
    )
import Cardano.Wallet.Tools.Vault.Passphrase
    ( Confirmation (AskTwice)
    , renderPassphraseRefusal
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( OpenedKey (..)
    , generatePaymentSigningKey
    , verificationKey
    )
import Cardano.Wallet.Tools.Vault.Scrypt (sealVault)
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( PassphraseChoice
    , passphraseSourceFor
    , readPassphraseFrom
    , variableRefusal
    )
import Cardano.Wallet.Tools.Wallet.Settings
    ( networkMagicSetting
    , passphraseChoiceParser
    , vaultFileToCreate
    , workFactorSetting
    )
import Control.Exception (IOException, try)
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , runExceptT
    , throwE
    )
import Crypto.Age.Scrypt (WorkFactor)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import OptEnvConf (Parser)
import System.Posix.Files (getSymbolicLinkStatus)

-- | What @create@ was asked to do.
data CreateOptions = CreateOptions
    { createVaultPath :: FilePath
    -- ^ the vault file to create, which must not exist
    , createNetworkMagic :: Word32
    -- ^ the network the printed address is for
    , createPassphrase :: PassphraseChoice
    -- ^ where the passphrase comes from
    , createWorkFactor :: WorkFactor
    -- ^ the scrypt work factor recorded in the vault
    }
    deriving stock (Eq, Show)

-- | The settings @create@ reads, from the shared group.
createParser :: Parser CreateOptions
createParser =
    CreateOptions
        <$> vaultFileToCreate
        <*> networkMagicSetting
        <*> passphraseChoiceParser
        <*> workFactorSetting

{- | Draw a key, seal it into a new vault, and say its address. The path is
checked free and the passphrase weighed against the network before any
passphrase is asked, and the vault is created exclusively, so a refusal
leaves nothing behind.
-}
runCreate :: [String] -> CreateOptions -> IO (Either Text Text)
runCreate variables options = runExceptT $ do
    taken <- lift (pathTaken (createVaultPath options))
    when taken . throwE . renderVaultRefusal $
        VaultPathExists (createVaultPath options)
    from <-
        ExceptT
            . either
                (fmap (Left . T.pack) . variableRefusal variables)
                (pure . Right)
            $ passphraseSourceFor
                (createNetworkMagic options)
                (createPassphrase options)
    passphrase <-
        ExceptT . fmap (first renderPassphraseRefusal) $
            readPassphraseFrom AskTwice from
    key <- lift generatePaymentSigningKey
    vault <-
        ExceptT . fmap (first renderVaultRefusal) $
            sealVault (createWorkFactor options) passphrase key
    ExceptT . fmap (first renderVaultRefusal) $
        createVaultFile (createVaultPath options) vault
    maybe
        (throwE "the address of the new key cannot be made")
        pure
        ( enterpriseAddress
            (createNetworkMagic options)
            (verificationKey (OpenedPlain key))
        )

-- | Whether anything is at the path, a symbolic link included.
pathTaken :: FilePath -> IO Bool
pathTaken path =
    either (\(_ :: IOException) -> False) (const True)
        <$> try (getSymbolicLinkStatus path)
