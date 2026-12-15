{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Seal
Description : @seal@: put a signing key into an age vault
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.Seal
    ( sealParser
    ) where

import Cardano.Wallet.Tools.Cli.Vault (VaultSealOptions (..))
import Cardano.Wallet.Tools.Wallet.Settings
    ( passphraseSourceParser
    , signingKeyFile
    , vaultFileToCreate
    , workFactorSetting
    )
import OptEnvConf (Parser)

-- | The settings @seal@ reads, from the shared group.
sealParser :: Parser VaultSealOptions
sealParser =
    VaultSealOptions
        <$> signingKeyFile "Plaintext cardano-cli signing key to seal"
        <*> vaultFileToCreate
        <*> passphraseSourceParser
        <*> workFactorSetting
