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
    ) where

import Autodocodec (HasCodec (..), JSONCodec, bimapCodec)
import Cardano.Wallet.Tools.Cli.Vault (SigningKeySource (..))
import Cardano.Wallet.Tools.Vault.Passphrase (PassphraseSource (..))
import Cardano.Wallet.Tools.Vault.Payload (IdentitySelector (..))
import Cardano.Wallet.Tools.Vault.Scrypt (vaultWorkFactorCap)
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( PassphraseChoice (..)
    )
import Crypto.Age.Scrypt (WorkFactor (..), mkWorkFactor)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
import Foreign.C.Types (CInt)
import OptEnvConf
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

-- | The bundle file @bundle check@ reads.
bundleFile :: Parser FilePath
bundleFile =
    setting
        [ argument
        , reader str
        , metavar "FILE"
        , env "BUNDLE"
        , conf "bundle"
        , help "Path to a bundle v1 JSON file"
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
