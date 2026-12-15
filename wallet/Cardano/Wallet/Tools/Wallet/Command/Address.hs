{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Address
Description : @address@: the enterprise address of a signing key
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.Address
    ( AddressOptions (..)
    , addressParser
    , runAddress
    ) where

import Cardano.Wallet.Tools.Ledger.Address (enterpriseAddress)
import Cardano.Wallet.Tools.Vault.Payload (verificationKey)
import Cardano.Wallet.Tools.Wallet.Passphrase (variableRefusal)
import Cardano.Wallet.Tools.Wallet.Settings
    ( SignerSource
    , networkMagicSetting
    , signerSourceParser
    )
import Cardano.Wallet.Tools.Wallet.Signer (openSigner, resolveSigner)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , runExceptT
    , throwE
    )
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import OptEnvConf (Parser)

-- | What @address@ was asked to do.
data AddressOptions = AddressOptions
    { addressSigner :: SignerSource
    -- ^ the key, in a vault or a file
    , addressNetworkMagic :: Word32
    -- ^ the network the address is for
    }
    deriving stock (Eq, Show)

-- | The settings @address@ reads, from the shared group.
addressParser :: Parser AddressOptions
addressParser = AddressOptions <$> signerSourceParser <*> networkMagicSetting

-- | The address of the key, as @create@ printed it for the same network.
runAddress :: [String] -> AddressOptions -> IO (Either Text Text)
runAddress variables options = runExceptT $ do
    resolved <-
        ExceptT
            . either
                (fmap (Left . T.pack) . variableRefusal variables)
                (pure . Right)
            $ resolveSigner (addressNetworkMagic options) (addressSigner options)
    (key, _) <- ExceptT (openSigner resolved)
    maybe
        (throwE "the address of the key cannot be made")
        pure
        ( enterpriseAddress (addressNetworkMagic options) (verificationKey key)
        )
