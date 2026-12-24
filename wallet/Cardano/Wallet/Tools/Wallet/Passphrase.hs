{- |
Module      : Cardano.Wallet.Tools.Wallet.Passphrase
Description : Where the passphrase of a vault is read from, and where it may not be
License     : Apache-2.0

A passphrase comes from the descriptor a command names, else from the
development variable, else from the terminal. The variable is for
development networks only: it is refused by name on mainnet, preprod and
preview, and when it is set and empty. The descriptor wins over it, and
a command that names one never consults the variable. A passphrase is
never a flag or a key of the configuration file.
-}
module Cardano.Wallet.Tools.Wallet.Passphrase
    ( -- * What a command line and the environment gave
      PassphraseChoice (..)
    , passphraseVariable
    , variableRefusal

      -- * Where it is read from
    , ReadFrom
    , passphraseSourceFor
    , readPassphraseFrom
    , readOpeningPassphraseFrom

      -- * Refusals
    , DevelopmentRefusal (..)
    , publicNetworks
    ) where

import Cardano.Wallet.Tools.Vault.CoreDump (forbidCoreDumps)
import Cardano.Wallet.Tools.Vault.Passphrase
    ( Confirmation
    , Passphrase
    , PassphraseRefusal
    , PassphraseSource (..)
    , mkPassphrase
    , readOpeningPassphrase
    , readPassphrase
    )
import Control.Monad (filterM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Word (Word32)
import System.Environment (lookupEnv)

{- | The descriptor a command was given and the value of the development
variable, as the environment holds it. It shows without the value.
-}
data PassphraseChoice = PassphraseChoice
    { chosenDescriptor :: Maybe Int
    , chosenVariable :: Maybe ByteString
    }
    deriving stock (Eq)

instance Show PassphraseChoice where
    show (PassphraseChoice descriptor variable) =
        "PassphraseChoice "
            <> show descriptor
            <> maybe " Nothing" (const " (Just <passphrase>)") variable

-- | The name of the development variable, under the canonical prefix.
passphraseVariable :: String
passphraseVariable = "CWT_PASSPHRASE"

-- | The networks that are public, by name and network magic.
publicNetworks :: [(String, Word32)]
publicNetworks =
    [ ("mainnet", 764824073)
    , ("preprod", 1)
    , ("preview", 2)
    ]

-- | Why the variable cannot be the passphrase.
data DevelopmentRefusal
    = -- | the variable is set and holds nothing
      VariableEmpty
    | -- | the variable is set on a public network, naming it and its magic
      VariablePublic String Word32
    deriving stock (Eq, Show)

{- | One line naming the refusal and the variable that was read; it never
carries the passphrase.
-}
renderDevelopmentRefusal :: String -> DevelopmentRefusal -> String
renderDevelopmentRefusal variable = \case
    VariableEmpty ->
        variable
            <> " is set but empty: give it a passphrase, or unset it"
    VariablePublic name magic ->
        variable
            <> " is set and the network is "
            <> name
            <> " (network magic "
            <> show magic
            <> "), but the variable is for development networks only: unset it and type the passphrase, or name --passphrase-fd"

-- | A place a passphrase is read from, after the network was weighed.
data ReadFrom
    = FromSource PassphraseSource
    | FromVariable ByteString
    deriving stock (Eq)

{- | The place the passphrase of a command on a network is read from: the
descriptor when one is named, then the variable on a development
network, then the terminal. Pure: nothing is read and nothing is opened.
-}
passphraseSourceFor
    :: Word32 -> PassphraseChoice -> Either DevelopmentRefusal ReadFrom
passphraseSourceFor magic (PassphraseChoice descriptor variable) =
    case (descriptor, variable) of
        (Just n, _) -> Right (FromSource (PassphraseDescriptor n))
        (Nothing, Nothing) -> Right (FromSource PassphraseTerminal)
        (Nothing, Just value)
            | Just name <- lookup magic publicNames ->
                Left (VariablePublic name magic)
            | BS.null value -> Left VariableEmpty
            | otherwise -> Right (FromVariable value)
  where
    publicNames = [(m, name) | (name, m) <- publicNetworks]

-- | Read the passphrase from the place chosen.
readPassphraseFrom
    :: Confirmation
    -> ReadFrom
    -> IO (Either PassphraseRefusal Passphrase)
readPassphraseFrom confirmation = \case
    FromSource source -> readPassphrase confirmation source
    FromVariable value -> forbidCoreDumps >> pure (mkPassphrase value)

-- | Read the passphrase that opens a vault, a terminal asked with the prompt.
readOpeningPassphraseFrom
    :: Text
    -> ReadFrom
    -> IO (Either PassphraseRefusal Passphrase)
readOpeningPassphraseFrom prompt = \case
    FromSource source -> readOpeningPassphrase prompt source
    FromVariable value -> forbidCoreDumps >> pure (mkPassphrase value)

{- | The refusal as a line, naming the variable that was read: the first of
the names the program reads that is set in the environment, in the order
it reads them, and the last name when none is.
-}
variableRefusal :: [String] -> DevelopmentRefusal -> IO String
variableRefusal names refusal = do
    set <- filterM (fmap (/= Nothing) . lookupEnv) names
    pure . (`renderDevelopmentRefusal` refusal) $ case (set, reverse names) of
        (first : _, _) -> first
        ([], last' : _) -> last'
        ([], []) -> passphraseVariable
