{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Fido2
Description : Explicit flags for FIDO2 vaults and transaction signing
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.Fido2 (vaultCreateParser, vaultRekeyParser, fido2KeySourceParser) where

import Cardano.Wallet.Tools.Cli.Fido2
import Cardano.Wallet.Tools.Wallet.Settings (vaultFileToCreate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import OptEnvConf

-- | Require explicit selection of FIDO2 and of the key to seal.
vaultCreateParser :: Parser VaultCreateOptions
vaultCreateParser =
    VaultCreateOptions
        <$ setting
            [switch (), long "fido2", help "Encrypt for FIDO2 authenticators"]
        <*> recipients
        <*> fileOption "signing-key" "Plaintext signing key to seal"
        <*> vaultFileToCreate

-- | Read the existing vault and write a separate file.
vaultRekeyParser :: Parser VaultRekeyOptions
vaultRekeyParser =
    VaultRekeyOptions
        <$> fileOption "vault" "FIDO2 vault to read without changing it"
        <*> identityOption
        <*> recipients
        <*> vaultFileToCreate

-- | Both files are required to sign.
fido2KeySourceParser :: Parser Fido2KeySource
fido2KeySourceParser =
    Fido2KeySource
        <$> fileOption "fido2-vault" "FIDO2 signing key vault"
        <*> identityOption

fileOption :: String -> String -> Parser FilePath
fileOption flagName description =
    setting
        [option, long flagName, reader str, metavar "FILE", help description]

identityOption :: Parser FilePath
identityOption =
    fileOption
        "fido2-identity"
        "Age identity file for the fido2-hmac plugin"

recipients :: Parser (NonEmpty Text)
recipients = (:|) <$> recipient <*> many recipient
  where
    recipient =
        T.pack
            <$> setting
                [ option
                , long "recipient"
                , reader str
                , metavar "RECIPIENT"
                , help "An age1fido2-hmac1… recipient (repeat for several)"
                ]
