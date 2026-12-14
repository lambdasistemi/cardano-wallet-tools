{- |
Module      : Cardano.Wallet.Tools.Wallet
Description : The wallet command tree, mountable in any host
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The wallet commands as one @opt-env-conf@ parser and the runner that
performs them. A program (@cwt@, or a host that mounts the tree under
a command of its own) gets the same commands, flags, environment
variables, configuration keys and help from here, and declares none of
them.

The names are one set, the same in every program that contains the tree:
the environment variables are @CWT_*@, the flags are the flags, and one
configuration file, named by @--wallet-config@ or @CWT_CONFIG_FILE@ and
by default under @$XDG_CONFIG_HOME/cwt/@, belongs to the wallet library.
A host decides how its users invoke the tree, and may add names of its
own in front of the canonical ones: a flag, then the host's variable,
then the canonical variable, then the file, then the default. That is
'WalletMount'.

A command line the library cannot read ends as @opt-env-conf@ ends it.
A command the tree refuses after reading it ends with its own status,
listed in 'exitStatuses', which is never the status of a command line
that could not be read.
-}
module Cardano.Wallet.Tools.Wallet
    ( -- * Mounting
      WalletMount (..)
    , defaultWalletMount
    , walletSummary
    , walletVersion

      -- * The settings, for a host's own commands
    , walletSettings
    , withWalletSettings
    , SigningKeySource

      -- * Exit statuses
    , exitStatuses
    , walletExamples

      -- * The tree
    , WalletCommand (..)
    , walletParser
    , runWallet
    ) where

import Cardano.Wallet.Tools.Cli.Vault
    ( SignerUsed (..)
    , SigningKeySource (..)
    , VaultSealOptions
    , loadSignerUsed
    , runVaultSeal
    )
import Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( BundleCheckOptions
    , runBundleCheck
    )
import Cardano.Wallet.Tools.Sign
    ( attachWitnesses
    , signTxBody
    , transactionBodyBytes
    )
import Cardano.Wallet.Tools.Wallet.Command.BundleCheck
    ( bundleCheckParser
    )
import Cardano.Wallet.Tools.Wallet.Command.Seal (sealParser)
import Cardano.Wallet.Tools.Wallet.Identity (builtVersion)
import Cardano.Wallet.Tools.Wallet.Settings
    ( signingKeySourceParser
    )
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Version (Version)
import OptEnvConf
import Path (Abs, File, Path, toFilePath)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.IO (hPutStr, hPutStrLn, stderr)

{- | What a host decides about the tree: how its users invoke it (the
words before a command, which a refusal and an example name) and,
optionally, a prefix of its own for the environment variables, read
before the canonical @CWT_@ ones. The names of the flags and of the
configuration keys are not the host's to change.
-}
data WalletMount = WalletMount
    { mountInvocation :: String
    -- ^ how the tree is invoked: @cwt@, or @host wallet@ in a host
    , mountEnvOverride :: Maybe String
    -- ^ a prefix, such as @HOST_@, that names every variable again
    }
    deriving stock (Eq, Show)

-- | The mount of @cwt@: the canonical names alone.
defaultWalletMount :: WalletMount
defaultWalletMount =
    WalletMount
        { mountInvocation = "cwt"
        , mountEnvOverride = Nothing
        }

{- | The version of the wallet a program embeds: the release of the library
and the commit it was built from, as @opt-env-conf@ states a version. A
host hands it to the library that runs it, so its @--version@ names
the wallet.
-}
walletVersion :: Version
walletVersion = builtVersion

-- | What the wallet commands are for, in one line.
walletSummary :: String
walletSummary =
    "Cardano wallet operator: keep a signing key in an age vault, check and sign"

-- | One constructor per command; only 'walletParser' builds one.
data WalletCommand
    = Seal VaultSealOptions
    | SignTx SigningKeySource
    | BundleCheck BundleCheckOptions
    deriving stock (Eq, Show)

-- | The whole tree: every command and every setting.
walletParser :: WalletMount -> Parser WalletCommand
walletParser mount =
    withWalletSettings mount $
        commands
            [ command
                "seal"
                "Encrypt a signing key into an age scrypt vault"
                (Seal <$> sealParser)
            , command
                "sign-tx"
                "Attach a vkey witness to a transaction: CBOR hex on stdin, signed hex on stdout"
                (SignTx <$> signingKeySourceParser)
            , command
                "bundle"
                "Inspect bundles of unsigned transactions"
                ( commands
                    [ command
                        "check"
                        "Run the offline checks of a bundle v1 file: no network, no key"
                        (BundleCheck <$> bundleCheckParser)
                    ]
                )
            ]

{- | The statuses the tree ends with. A command line that cannot be read
ends as @opt-env-conf@ ends it, with status 1; a command the tree
refuses after reading it ends with the status of that command.
-}
exitStatuses :: [(Int, String)]
exitStatuses =
    [ (0, "the command did what it was asked")
    ,
        ( 1
        , "the command line could not be read: opt-env-conf's own message on standard error, nothing done"
        )
    , (sealRefused, "seal refused: no vault was created")
    ,
        ( signTxRefused
        , "sign-tx refused: no signed transaction was written"
        )
    ,
        ( bundleCheckRefused
        , "bundle check refused: the file could not be read, or a check failed; one line per failure on standard error"
        )
    ]

sealRefused, signTxRefused, bundleCheckRefused :: Int
sealRefused = 20
signTxRefused = 21
bundleCheckRefused = 22

{- | Perform a command and say how it ended. It never exits the program:
the host decides what an exit status does.
-}
runWallet :: WalletMount -> WalletCommand -> IO ExitCode
runWallet mount = \case
    Seal options ->
        runVaultSeal options >>= \case
            Right () -> pure ExitSuccess
            Left refusal -> refuse sealRefused (T.unpack refusal)
    SignTx source ->
        runExceptT (signTransaction (mountInvocation mount) source) >>= \case
            Right () -> pure ExitSuccess
            Left refusal -> refuse signTxRefused refusal
    BundleCheck options ->
        runBundleCheck options >>= \case
            Right summary -> putStrLn summary >> pure ExitSuccess
            Left failures ->
                hPutStr stderr (unlines failures)
                    >> pure (ExitFailure bundleCheckRefused)
  where
    refuse status message =
        hPutStrLn stderr (mountInvocation mount <> ": " <> message)
            >> pure (ExitFailure status)

-- | The transaction on stdin, signed, on stdout; or what refused it.
signTransaction :: String -> SigningKeySource -> ExceptT String IO ()
signTransaction label source = do
    (signer, used) <-
        ExceptT (first T.unpack <$> loadSignerUsed source)
    liftIO
        ( hPutStrLn stderr (label <> ": signing with " <> describeSigner used)
        )
    hex <- liftIO BS.getContents
    txBytes <-
        except . first ("invalid CBOR hex: " <>) $
            B16.decode (BS.dropWhileEnd blank hex)
    body <-
        except . first (("cannot extract tx body: " <>) . show) $
            transactionBodyBytes txBytes
    witness <- liftIO (signTxBody signer body)
    signed <-
        except . first (("cannot attach witness: " <>) . show) $
            attachWitnesses [witness] txBytes
    liftIO (BS.putStr (B16.encode signed))
  where
    blank c = c == 10 || c == 13 || c == 32

-- | The variables of the canonical prefix.
canonicalPrefix :: String
canonicalPrefix = "CWT_"

{- | Every variable a setting reads, under the canonical prefix, and under
the host's own first when it has one.
-}
withEnvNames :: WalletMount -> Parser a -> Parser a
withEnvNames mount = parserMapSetting $ \s ->
    s{settingEnvVars = expand <$> settingEnvVars s}
  where
    expand vars =
        NE.fromList $
            maybe
                []
                (\host -> NE.toList (NE.map (prefixEnvVarSetting host) vars))
                (mountEnvOverride mount)
                <> NE.toList (NE.map (prefixEnvVarSetting canonicalPrefix) vars)

{- | The one wallet configuration file: the one named, or the one under
the configuration directory of the user.
-}
walletConfigFile :: WalletMount -> Parser (Path Abs File)
walletConfigFile mount =
    named <|> xdgYamlConfigFile "cwt"
  where
    named =
        checkMapIO configFileExists . filePathSetting $
            ( [ option
              , long "wallet-config"
              , help
                    "Wallet configuration file (default: $XDG_CONFIG_HOME/cwt/config.yaml)"
              ]
                <> [ unprefixedEnv (host <> "CONFIG_FILE")
                   | Just host <- [mountEnvOverride mount]
                   ]
                <> [unprefixedEnv (canonicalPrefix <> "CONFIG_FILE")]
            )
    configFileExists path = do
        present <- doesFileExist (toFilePath path)
        pure $
            if present
                then Right path
                else
                    Left
                        ( "the wallet configuration file does not exist: "
                            <> toFilePath path
                        )

{- | An example command line of each command that writes, for an
invocation prefix: the page of the documentation shows them, for the
prefix of its program. The words of a command line are the command's,
whatever the prefix.
-}
walletExamples :: String -> [([String], [String])]
walletExamples invocation =
    [
        ( ["seal"]
        ,
            [ invocation
                <> " seal --signing-key payment.skey --out payment.age"
            ]
        )
    ,
        ( ["sign-tx"]
        ,
            [ invocation
                <> " sign-tx --signing-key-vault payment.age < tx.hex > signed.hex"
            ]
        )
    ,
        ( ["bundle", "check"]
        , [invocation <> " bundle check bundle.json"]
        )
    ]

{- | The shared settings of the wallet, on their own: where a signing key
comes from (a vault with its passphrase source and identity, or a key
file), read from the flags, the variables and the keys of the wallet
configuration file that the tree reads, with the same names. A command of
a host that is not a wallet command takes its vault setting from here, and
a later slice adds the network and the provider to this group.

The wallet configuration file and the variables of the mount are
installed around it, as 'withWalletSettings' installs them around every
parser it is given.
-}
walletSettings :: WalletMount -> Parser SigningKeySource
walletSettings mount = withWalletSettings mount signingKeySourceParser

{- | Read a parser with the wallet's configuration file and the variables of
the mount: the flag @--wallet-config@, the variable @CWT_CONFIG_FILE@ and
the default file, and every variable under the canonical prefix and the
host's own. The tree is read this way, and a host reads its own commands
this way to share the settings.
-}
withWalletSettings :: WalletMount -> Parser a -> Parser a
withWalletSettings mount =
    withYamlConfig (Just <$> walletConfigFile mount)
        . withEnvNames mount

{- | The signer a command says it used: the key file, or the vault and the
identity of it that signs, or that it holds none.
-}
describeSigner :: SignerUsed -> String
describeSigner = \case
    KeyFileUsed path -> "key file " <> path
    VaultUsed path Nothing -> "vault " <> path <> ", no identity"
    VaultUsed path (Just label) ->
        "vault " <> path <> ", identity " <> T.unpack label
