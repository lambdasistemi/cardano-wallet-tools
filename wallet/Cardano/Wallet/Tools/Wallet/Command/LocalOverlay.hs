{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.LocalOverlay
Description : @local-overlay@: the overlay of a signing key, for @sign@
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.LocalOverlay
    ( localOverlayParser
    , runLocalOverlay
    ) where

import Cardano.Wallet.Tools.Ledger.Address
    ( enterpriseAddress
    , keyHashOfVerificationKey
    )
import Cardano.Wallet.Tools.Ledger.LocalOverlay (payerOverlay)
import Cardano.Wallet.Tools.Vault.Payload (verificationKey)
import Cardano.Wallet.Tools.Wallet.Command.Address
    ( AddressOptions (..)
    , addressParser
    )
import Cardano.Wallet.Tools.Wallet.Passphrase (variableRefusal)
import Cardano.Wallet.Tools.Wallet.Signer (openSigner, resolveSigner)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    )
import Data.Text (Text)
import Data.Text qualified as T
import OptEnvConf (Parser)

{- | The settings @local-overlay@ reads: the key, in a vault or a file, and
the network, as @address@ reads them.
-}
localOverlayParser :: Parser AddressOptions
localOverlayParser = addressParser

{- | The overlay of the key, in Turtle: the payer, and the same key labelled
with its address on the network. It is what @sign --local-overlay@ accepts
for that key.
-}
runLocalOverlay
    :: [String] -> AddressOptions -> IO (Either Text Text)
runLocalOverlay variables options = runExceptT $ do
    resolved <-
        ExceptT
            . either
                (fmap (Left . T.pack) . variableRefusal variables)
                (pure . Right)
            $ resolveSigner (addressNetworkMagic options) (addressSigner options)
    (key, _) <- ExceptT (openSigner resolved)
    let vkey = verificationKey key
    except $
        maybe
            (Left "the overlay of the key cannot be made")
            Right
            ( payerOverlay
                <$> keyHashOfVerificationKey vkey
                <*> enterpriseAddress (addressNetworkMagic options) vkey
            )
