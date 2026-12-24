{- |
Module      : Cardano.Wallet.Tools.Wallet.Settings
Description : The settings of the wallet, declared once, shared by every command
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The group of settings every wallet command draws from. A command takes
the ones it reads, so that its page shows its own; a later slice adds
its settings here and not in a command. Each is an ordinary
@opt-env-conf@ setting: a flag, a variable (under the prefix of the
mount) and a key of the wallet configuration file, all honoured, in
that order, and none required as a flag when the variable or the file
gives it.

The passphrase itself is a setting of none: it comes from a terminal or
from the descriptor named here, and from nowhere else.
-}
module Cardano.Wallet.Tools.Wallet.Settings
    ( -- * Keys and vaults
      signingKeyFile
    , signingKeySourceParser
    , SignerSource (..)
    , signerSourceParser
    , passphraseChoiceParser
    , vaultFileToCreate
    , passphraseSourceParser
    , workFactorSetting

      -- * The network
    , networkMagicSetting

      -- * Bundles
    , bundleFile
    , witnessDirectory

      -- * Rules
    , RuleSetting (..)
    , rulesDirectory
    , rulesIdentity
    , rulesSetting
    , localOverlayFile
    , bundleCheckLocalOverlayFile
    , rulesWithLocalOverlay

      -- * The context layer
    , contextSettings
    , defaultContextKey
    , configurationFileKey
    , walletConfiguration

      -- * The chain
    , providerSettingsParser
    , witnessPaths
    , receiptFile
    , jsonReceipt
    , confirmTimeoutSetting
    ) where

import Autodocodec (HasCodec (..), JSONCodec, bimapCodec)
import Autodocodec.Yaml (readYamlConfigFile)
import Cardano.Tx.RuleSet
    ( PackageIdentity
    , parsePackageIdentity
    , renderPackageIdentity
    )
import Cardano.Wallet.Tools.Cli.Vault (SigningKeySource (..))
import Cardano.Wallet.Tools.Vault.Passphrase (PassphraseSource (..))
import Cardano.Wallet.Tools.Vault.Payload (IdentitySelector (..))
import Cardano.Wallet.Tools.Vault.Scrypt (vaultWorkFactorCap)
import Cardano.Wallet.Tools.Wallet.Backend (ProviderSettings (..))
import Cardano.Wallet.Tools.Wallet.Context
    ( ContextSettings (..)
    , layerPresent
    )
import Cardano.Wallet.Tools.Wallet.Context.Store
    ( presence
    , yamlObject
    )
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( PassphraseChoice (..)
    )
import Crypto.Age.Scrypt (WorkFactor (..), mkWorkFactor)
import Data.Aeson qualified as JSON
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
import Foreign.C.Types (CInt)
import OptEnvConf
import Path.IO (resolveFile')
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (tryIOError)
import Text.Read (readMaybe)

-- | @--signing-key FILE@: a plaintext @cardano-cli@ signing key.
signingKeyFile :: String -> Parser FilePath
signingKeyFile description =
    setting
        [ option
        , long "signing-key"
        , reader str
        , metavar "FILE"
        , env "SIGNING_KEY"
        , conf "signing-key"
        , help description
        ]

{- | Where @sign-tx@ takes its signing key from: a signer named on the
command line, which wins over what the environment or the wallet
configuration file name; then a vault, with its passphrase source and an
optional identity, then a plaintext key file, from any source. The vault
comes before the key file: it is the way a key is kept.
-}
signingKeySourceParser :: Parser SigningKeySource
signingKeySourceParser =
    signerWith PlaintextKey VaultKey passphraseSourceParser

{- | Where a command that may read the development passphrase takes its
signing key from: the same flags, variables and keys as
'signingKeySourceParser', with the passphrase of a vault chosen among the
descriptor, the development variable and the terminal.
-}
signerSourceParser :: Parser SignerSource
signerSourceParser =
    signerWith SignerKeyFile SignerVault passphraseChoiceParser

-- | A signing key source of a command that reads the development passphrase.
data SignerSource
    = -- | a plaintext @cardano-cli@ signing key file
      SignerKeyFile FilePath
    | -- | a vault, where its passphrase comes from, an optional identity
      SignerVault FilePath PassphraseChoice (Maybe IdentitySelector)
    deriving stock (Eq, Show)

{- | The flags of a signer, built once for every command that signs or
asks for an address: a key file named on the command line, then a vault,
then a key file from any source.
-}
signerWith
    :: (FilePath -> source)
    -> (FilePath -> passphrase -> Maybe IdentitySelector -> source)
    -> Parser passphrase
    -> Parser source
signerWith keyFile vaultOf passphrase =
    explicitKeyFile <|> vaultKey <|> plaintextKey
  where
    -- a key file named on the command line wins over a vault that the
    -- environment or the wallet configuration file names: this reads the
    -- flag alone, and is not shown, the next alternatives are the setting
    explicitKeyFile =
        keyFile
            <$> setting
                [ option
                , long "signing-key"
                , reader str
                , metavar "FILE"
                , hidden
                , help "Plaintext cardano-cli signing key, named on the command line"
                ]
    plaintextKey =
        keyFile
            <$> signingKeyFile
                "Plaintext cardano-cli signing key (a key not kept in a vault)"
    vaultKey =
        vaultOf
            <$> setting
                [ option
                , long "signing-key-vault"
                , reader str
                , metavar "FILE"
                , env "SIGNING_KEY_VAULT"
                , conf "signing-key-vault"
                , help "Age vault holding the signing key"
                ]
            <*> passphrase
            <*> optional
                ( IdentitySelector . T.pack
                    <$> setting
                        [ option
                        , long "vault-identity"
                        , reader str
                        , metavar "LABEL"
                        , env "VAULT_IDENTITY"
                        , conf "vault-identity"
                        , help
                            "Identity to sign with, in a vault holding several"
                        ]
                )

{- | @--out FILE@: the vault file to create; it must not exist. A flag
only: where a file is created is said by the command, not by a profile.
-}
vaultFileToCreate :: Parser FilePath
vaultFileToCreate =
    setting
        [ option
        , long "out"
        , reader str
        , metavar "FILE"
        , help "Vault file to create; it must not exist"
        , example "payment.age"
        ]

{- | The terminal unless a descriptor is named: @--passphrase-fd N@. A flag
only: a descriptor kept in a profile or exported in a shell would name
the wrong stream in another process. The passphrase is read from the
descriptor, not from the setting.
-}
passphraseSourceParser :: Parser PassphraseSource
passphraseSourceParser =
    maybe PassphraseTerminal (PassphraseDescriptor . descriptorNumber)
        <$> optional
            ( setting
                [ option
                , long "passphrase-fd"
                , reader (wholeReader "a descriptor number" mkDescriptor)
                , metavar "N"
                , help
                    "Read the passphrase from the inherited descriptor N (default: ask on /dev/tty)"
                ]
            )

-- | A descriptor number: not negative, and a number a descriptor can be.
newtype Descriptor = Descriptor {descriptorNumber :: Int}
    deriving stock (Eq, Show)

-- | The descriptor of a whole number, or why it is none.
mkDescriptor :: Integer -> Either String Descriptor
mkDescriptor n =
    Descriptor . fromInteger
        <$> within "a descriptor number" (0, fromIntegral (maxBound :: CInt)) n

{- | The one way a whole number is read by a setting. The text of a flag or
of a variable is read as an unbounded 'Integer', and so is a number of
the configuration file; the bound is checked on the 'Integer' and only
then is the number narrowed, so a number out of the range is refused
whatever the width of an @Int@ and whichever source it came from.
-}
wholeReader :: String -> (Integer -> Either String a) -> Reader a
wholeReader what make =
    eitherReader $ \raw ->
        maybe (Left ("expected " <> what)) make (readMaybe raw)

{- | The codec of the configuration file for a whole number with the same
constructor: the number is read as an 'Integer' and made by it.
-}
wholeCodec
    :: (Integer -> Either String a) -> (a -> Integer) -> JSONCodec a
wholeCodec make unmake = bimapCodec make unmake (codec :: JSONCodec Integer)

-- | A whole number within bounds, or the sentence that names them.
within
    :: String -> (Integer, Integer) -> Integer -> Either String Integer
within what (low, high) n
    | n >= low && n <= high = Right n
    | otherwise =
        Left
            ("expected " <> what <> " from " <> show low <> " to " <> show high)

{- | A scrypt work factor of a vault: from 1 to the cap. The only way to
make one is 'mkWalletWorkFactor', and the reader of a flag or a variable
and the codec of the configuration file both go through it, so a value
is accepted or refused the same way from every source.
-}
newtype WalletWorkFactor = WalletWorkFactor {walletWorkFactor :: WorkFactor}
    deriving stock (Eq, Show)

-- | The work factor of a whole number, or why it is none.
mkWalletWorkFactor :: Integer -> Either String WalletWorkFactor
mkWalletWorkFactor n = do
    inRange <- within "a work factor" (1, capNumber) n
    maybe
        (Left "expected a work factor the vault can record")
        (Right . WalletWorkFactor)
        (mkWorkFactor (fromInteger inRange))

-- | A work factor as the configuration file spells it: a number.
instance HasCodec WalletWorkFactor where
    codec =
        wholeCodec
            mkWalletWorkFactor
            (\(WalletWorkFactor (WorkFactor w)) -> fromIntegral w)

{- | @--work-factor N@: the scrypt work factor recorded in a vault, from 1
to the cap, which is the default.
-}
workFactorSetting :: Parser WorkFactor
workFactorSetting =
    walletWorkFactor
        <$> setting
            [ option
            , long "work-factor"
            , reader (wholeReader "a work factor" mkWalletWorkFactor)
            , metavar "N"
            , env "WORK_FACTOR"
            , conf "work-factor"
            , valueWithShown
                (show . capNumber')
                (WalletWorkFactor vaultWorkFactorCap)
            , help "Scrypt work factor, 1 to the cap"
            ]
  where
    capNumber' (WalletWorkFactor (WorkFactor w)) = fromIntegral w :: Int

-- | The cap as a number: the upper bound and its message.
capNumber :: Integer
capNumber = let WorkFactor cap = vaultWorkFactorCap in fromIntegral cap

{- | The rule set package a command applies: its directory, and the
identity the signer pinned for it, when one is pinned.
-}
data RuleSetting = RuleSetting
    { ruleSetDirectory :: FilePath
    -- ^ the package directory
    , ruleSetPin :: Maybe PackageIdentity
    -- ^ the identity the package must have
    }
    deriving stock (Eq, Show)

{- | @--rules DIR@: the rule set package, read by @sign@ and
@bundle check@. Without one no rule applies.
-}
rulesDirectory :: Parser (Maybe FilePath)
rulesDirectory =
    optional $
        setting
            [ option
            , long "rules"
            , reader str
            , metavar "DIR"
            , env "RULES"
            , conf "rules"
            , help
                "Rule set package every transaction of the bundle must satisfy (a directory, or the name of a package the context layer pins)"
            ]

{- | @--rules-identity IDENTITY@: the identity the rule set package must
have, as the publisher announced it: @sha256:@ and 64 lowercase hex digits.
-}
rulesIdentity :: Parser (Maybe PackageIdentity)
rulesIdentity =
    optional $
        setting
            [ option
            , long "rules-identity"
            , reader (eitherReader identity)
            , metavar "IDENTITY"
            , env "RULES_IDENTITY"
            , confWith "rules-identity" identityCodec
            , help
                "Identity the rule set package must have (sha256: and 64 lowercase hex digits); a package that differs is refused"
            ]
  where
    identity text =
        first
            (\why -> "rules-identity: " <> T.unpack why)
            (parsePackageIdentity (T.pack text))

{- | The rule set package of a command: the directory, with the identity
pinned for it. An identity with no directory is a refusal of the command
line.
-}
rulesSetting :: Parser (Maybe RuleSetting)
rulesSetting =
    checkMapEither pinned ((,) <$> rulesDirectory <*> rulesIdentity)
  where
    pinned = \case
        (Nothing, Just _) ->
            Left
                "rules-identity is set and there is no rule set package to pin: name one with --rules, CWT_RULES or rules"
        (directory, identity) ->
            Right (flip RuleSetting identity <$> directory)

{- | @--context DIR@: the directory of the signer's context layer. The
default directory and the wallet configuration file are keys the tree
puts in the configuration it reads, and no one sets them.
-}
contextSettings :: Parser ContextSettings
contextSettings =
    ContextSettings
        <$> contextDirectory
        <*> setting [conf defaultContextKey, hidden]
        <*> contextIdentity
        <*> setting [conf configurationFileKey, hidden]
  where
    contextDirectory =
        optional $
            setting
                [ option
                , long "context"
                , reader str
                , metavar "DIR"
                , env "CONTEXT"
                , conf "context"
                , help
                    "Directory of the context layer (default: $XDG_CONFIG_HOME/cwt/context)"
                ]
    contextIdentity =
        optional $
            setting
                [ confWith "context-identity" identityCodec
                , help
                    "Identity of the committed context layer, written by context commit: it has no flag and no variable"
                ]

{- | What the tree's settings read: the wallet configuration file, with the
path of that file and the default directory of the context layer, which
is beside the default file, put in under two keys of their own. A file
with nothing in it sets nothing, and so does a path nothing has the name
of; anything else that cannot be read is a refusal that names it.
-}
walletConfiguration
    :: FilePath
    -- ^ the wallet configuration file in use
    -> FilePath
    -- ^ the default wallet configuration file
    -> IO (Either String JSON.Object)
walletConfiguration file standard =
    presence file >>= \case
        Left why -> pure (refused (T.unpack why))
        Right False -> pure (Right (with KeyMap.empty))
        Right True ->
            tryIOError (BS.readFile file) >>= \case
                Left problem -> pure (refused (show problem))
                Right bytes
                    | yamlObject bytes == Just KeyMap.empty ->
                        pure (Right (with KeyMap.empty))
                    | otherwise ->
                        Right . with . fromMaybe KeyMap.empty
                            <$> (resolveFile' file >>= readYamlConfigFile)
  where
    refused why =
        Left
            ( "cannot read the wallet configuration file "
                <> file
                <> ": "
                <> why
            )
    with =
        add configurationFileKey file
            . add defaultContextKey (takeDirectory standard </> "context")
    add key = KeyMap.insert (Key.fromString key) . JSON.toJSON

{- | The key under which the tree gives its settings the default directory
of the context layer.
-}
defaultContextKey :: String
defaultContextKey = "cwt:default-context"

{- | The key under which the tree gives its settings the path of the wallet
configuration file in use.
-}
configurationFileKey :: String
configurationFileKey = "cwt:configuration-file"

-- | A package identity in the wallet configuration file.
identityCodec :: JSONCodec PackageIdentity
identityCodec =
    bimapCodec
        (first T.unpack . parsePackageIdentity)
        renderPackageIdentity
        (codec :: JSONCodec T.Text)

{- | @--local-overlay FILE@: the signer's own overlay, joined to the
package's by @sign@. It adds names to a package that is pinned and
shared; without one the package alone is read.
-}
localOverlayFile :: Parser (Maybe FilePath)
localOverlayFile =
    localOverlaySetting
        "The signer's own overlay (Turtle) joined to the rule set package's, superseded by the context layer; it only adds names, and every payment key it declares must be the key that signs"

{- | @--local-overlay FILE@ of @bundle check@: the same setting, which
joins the overlay to the package's. The payment keys the overlay
declares are shown there, not opened: they are checked when signing.
The text has no semicolon, so that the help page keeps the whole of it.
-}
bundleCheckLocalOverlayFile :: Parser (Maybe FilePath)
bundleCheckLocalOverlayFile =
    localOverlaySetting
        "The signer's own overlay (Turtle) joined to the rule set package's, superseded by the context layer: the payment keys it declares are shown and are checked when signing"

localOverlaySetting :: String -> Parser (Maybe FilePath)
localOverlaySetting description =
    optional $
        setting
            [ option
            , long "local-overlay"
            , reader str
            , metavar "FILE"
            , env "LOCAL_OVERLAY"
            , conf "local-overlay"
            , help description
            ]

{- | The context layer, the rule set package and the signer's own overlay
of a command, read together. An overlay with no package to join it to is
a refusal of the command line, unless there is a context layer: a pin of
the layer may give the package.
-}
rulesWithLocalOverlay
    :: Parser (Maybe FilePath)
    -> Parser (ContextSettings, Maybe RuleSetting, Maybe FilePath)
rulesWithLocalOverlay overlay =
    checkMapIO
        joined
        ((,,) <$> contextSettings <*> rulesSetting <*> overlay)
  where
    joined = \case
        given@(context, Nothing, Just _) -> do
            present <- layerPresent context
            pure $
                if present
                    then Right given
                    else
                        Left
                            "local-overlay is set and there is no rule set package to join it to: name one with --rules, CWT_RULES or rules"
        given -> pure (Right given)

-- | The bundle file @bundle check@ reads.
bundleFile :: Parser FilePath
bundleFile =
    setting
        [ argument
        , reader str
        , metavar "FILE"
        , env "BUNDLE"
        , conf "bundle"
        , help "Path to a bundle JSON file, version 1 or 2"
        ]

{- | The passphrase of a command that may read the development variable: the
descriptor of @--passphrase-fd@, which wins, and the value of the
variable. A flag and a variable only: never a key of the configuration
file, since a profile that holds a passphrase is a passphrase kept in a
file. Whether the variable may be used is decided with the network, when
the command runs.
-}
passphraseChoiceParser :: Parser PassphraseChoice
passphraseChoiceParser =
    PassphraseChoice . descriptorOf
        <$> passphraseSourceParser
        <*> optional
            ( TE.encodeUtf8 . T.pack
                <$> setting
                    [ reader str
                    , metavar "PASSPHRASE"
                    , env "PASSPHRASE"
                    , help
                        "Vault passphrase for a development network only; refused on mainnet, preprod and preview and when empty; --passphrase-fd wins"
                    ]
            )
  where
    descriptorOf = \case
        PassphraseDescriptor n -> Just n
        PassphraseTerminal -> Nothing

-- | A network magic: a whole number of 32 bits, whatever the source.
newtype NetworkMagic = NetworkMagic {networkMagicOf :: Word32}
    deriving stock (Eq, Show)

-- | The network magic of a whole number, or why it is none.
mkNetworkMagic :: Integer -> Either String NetworkMagic
mkNetworkMagic n =
    NetworkMagic . fromInteger
        <$> within "a network magic" (0, fromIntegral (maxBound :: Word32)) n

-- | A network magic as the configuration file spells it: a number.
instance HasCodec NetworkMagic where
    codec =
        wholeCodec
            mkNetworkMagic
            (toInteger . networkMagicOf)

{- | @--network-magic N@: the network a command is for. One setting for
every program that carries the wallet tree, so that all of them are on the
same network.
-}
networkMagicSetting :: Parser Word32
networkMagicSetting =
    networkMagicOf
        <$> setting
            [ option
            , long "network-magic"
            , reader (wholeReader "a network magic" mkNetworkMagic)
            , metavar "N"
            , env "NETWORK_MAGIC"
            , conf "network-magic"
            , help
                "Network magic of the network (764824073 mainnet, 1 preprod, 2 preview, 42 a development network)"
            ]

{- | @--out DIR@: where the witness files of a bundle are written. A flag
only, like the path of a vault: where a file is created is said by the
command.
-}
witnessDirectory :: Parser (Maybe FilePath)
witnessDirectory =
    optional $
        setting
            [ option
            , long "out"
            , reader str
            , metavar "DIR"
            , help
                "Directory for the witness files (default: the directory of the bundle)"
            , example "witnesses"
            ]

{- | Where the chain is read and submitted to: the Koios API, a file with a
bearer token for it, a directory of pinned network time, and the network
the settings select. Each is a flag, a variable and a key of the wallet
configuration file; the content of the token file is read by the backend
and never printed.
-}
providerSettingsParser :: Parser ProviderSettings
providerSettingsParser =
    ProviderSettings
        <$> setting
            [ option
            , long "koios-url"
            , reader str
            , metavar "URL"
            , env "KOIOS_URL"
            , conf "koios-url"
            , help "Base URL of the Koios API used to read the chain and to submit"
            , example "https://preprod.koios.rest/api/v1"
            ]
        <*> optional
            ( setting
                [ option
                , long "koios-token-file"
                , reader str
                , metavar "FILE"
                , env "KOIOS_TOKEN_FILE"
                , conf "koios-token-file"
                , help
                    "File holding a Koios bearer token; its contents are never printed"
                ]
            )
        <*> optional
            ( setting
                [ option
                , long "network-time"
                , reader str
                , metavar "DIR"
                , env "NETWORK_TIME"
                , conf "network-time"
                , help
                    "Directory of pinned network time, for the reads that convert slots and times; submit does not read it"
                ]
            )
        <*> networkMagicSetting

{- | @--witnesses PATH@, once for each: a witness file, or a directory
whose @.witness@ files are the witnesses.
-}
witnessPaths :: Parser [FilePath]
witnessPaths =
    many
        ( setting
            [ option
            , long "witnesses"
            , reader str
            , metavar "PATH"
            , help
                "A witness file written by sign, or a directory of them, where a file that fits no transaction of the bundle, carries a key none needs, or is for a transaction already on the chain is named on standard error and set aside (default: <transaction identity>.witness in the directory of the bundle, for each of its transactions); a file given by name must fit; give it once for each"
            , example "witnesses"
            ]
        )

{- | @--receipt FILE@: where the receipt is also written. A flag only: where
a file is created is said by the command.
-}
receiptFile :: Parser (Maybe FilePath)
receiptFile =
    optional $
        setting
            [ option
            , long "receipt"
            , reader str
            , metavar "FILE"
            , help
                "Also write the JSON receipt to FILE, created before anything is sent and not to exist already, and when everything was sent and the copy cannot be completed submit ends with status 26: the whole receipt is still on standard output and standard error names the file"
            , example "receipt.json"
            ]

{- | A wait in seconds: from 1 to a day. The only way to make one is
'mkConfirmSeconds', and the reader of a flag or a variable and the codec
of the configuration file both go through it.
-}
newtype ConfirmSeconds = ConfirmSeconds {confirmSeconds :: Int}
    deriving stock (Eq, Show)

-- | The wait of a whole number, or why it is none.
mkConfirmSeconds :: Integer -> Either String ConfirmSeconds
mkConfirmSeconds n =
    ConfirmSeconds . fromInteger
        <$> within "a number of seconds" (1, 86400) n

-- | A wait as the configuration file spells it: a number.
instance HasCodec ConfirmSeconds where
    codec =
        wholeCodec mkConfirmSeconds (toInteger . confirmSeconds)

{- | @--confirm-timeout SECONDS@: how long a transaction that was accepted
may wait to be seen on the chain before the run stops.
The command says what its user does after status 15, which is its own.
-}
confirmTimeoutSetting :: String -> Parser Int
confirmTimeoutSetting afterUnknown =
    confirmSeconds
        <$> setting
            [ option
            , long "confirm-timeout"
            , reader (wholeReader "a number of seconds" mkConfirmSeconds)
            , metavar "SECONDS"
            , env "CONFIRM_TIMEOUT"
            , conf "confirm-timeout"
            , valueWithShown (show . confirmSeconds) (ConfirmSeconds 600)
            , help
                ( "How long an accepted transaction may wait to be seen on the chain, in seconds, and the run ends with status 13: the transaction was accepted and not seen on the chain in time, and a failed read of the chain is tried again until --confirm-timeout runs out, and with status 15: the answer to the submission itself failed or was not understood, so "
                    <> afterUnknown
                )
            ]

{- | @--json@: print the JSON receipt where a summary would be printed, at a
terminal. A flag only, and no variable and no key of the configuration file:
no setting of this module is a switch, and what a command prints is said by
the command line that asks for it, not by a profile.
-}
jsonReceipt :: Parser Bool
jsonReceipt =
    fromMaybe False
        <$> optional
            ( setting
                [ switch True
                , long "json"
                , help
                    "Print the JSON receipt, as it is printed when standard output is not a terminal, instead of the summary of the run, one fact per line, that a terminal gets by default"
                ]
            )
