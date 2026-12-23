{- |
Module      : Cardano.Wallet.Tools.Wallet.BeforeSigning
Description : What a signer reads right before the passphrase
License     : Apache-2.0

The block printed above the prompt of @sign@, the prompt itself, the
address a context layer expects of a vault, and the refusals about that
address. Pure: every fact is already established when it arrives here.

An expected address is a record, never a proof: only the opened vault
says which key it holds, and every line naming the record says so.
-}
module Cardano.Wallet.Tools.Wallet.BeforeSigning
    ( -- * The expected key of a vault
      Expectation (..)
    , expectationOf
    , listedAmong

      -- * Names on one line
    , onOneLine

      -- * The block and the prompt
    , Facts (..)
    , KeyFacts (..)
    , beforeSigning
    , signingPrompt

      -- * Refusals
    , unlistedExpected
    , openedOtherKey
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Address (mainnetMagic)
import Cardano.Wallet.Tools.Ledger.Bundle (signerKeyHashes)
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Cardano.Wallet.Tools.Ledger.Names
    ( Names
    , addressNamed
    )
import Cardano.Wallet.Tools.Ledger.NetworkTime
    ( networkName
    , shortNetworkName
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( PinStatus (..)
    , identityLine
    )
import Cardano.Wallet.Tools.Wallet.Context.Format
    ( VaultRecord (..)
    , keyAddress
    )
import Data.ByteString (ByteString)
import Data.Char (GeneralCategory (..), generalCategory, isControl)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import System.FilePath (takeFileName)

{- | What a context layer says of a vault before it is opened: the address
it records, or nothing, with the identities under which it does record the
vault.
-}
data Expectation
    = Expected Text
    | Unknown [Text]
    deriving stock (Eq, Show)

{- | The expectation of a vault at an absolute path, opened for the
identity with the label: the record of exactly that path and that label.
-}
expectationOf
    :: [VaultRecord] -> FilePath -> Maybe Text -> Expectation
expectationOf records path label =
    case [recordAddress r | r <- here, recordLabel r == label] of
        address : _ -> Expected address
        [] -> Unknown (sort (mapMaybe recordLabel here))
  where
    here = filter ((== path) . recordVault) records

{- | Whether the payment key of the address is the payment key of one of
the signers. A script is no key, whatever its bytes.
-}
listedAmong :: NonEmpty Text -> Text -> Bool
listedAmong signers address = case keyAddress address of
    Right (Addr _ (KeyHashObj (KeyHash hash)) _) ->
        hashToBytes hash `elem` signerKeyHashes signers
    _ -> False

-- | What signs: a key file, or a vault still locked.
data KeyFacts
    = -- | the key file and the address of its key
      PlainKey FilePath Text
    | -- | the vault, the identity asked for, and what is expected of it
      SealedKey FilePath (Maybe Text) Expectation

-- | What is established when a signer is about to be asked.
data Facts = Facts
    { factsTransactions :: [ByteString]
    -- ^ the identities of the transactions, in the order of the bundle
    , factsMagic :: Word32
    -- ^ the network of the bundle
    , factsRules :: Maybe (PinStatus, RuleSetPackage)
    -- ^ the rule set package that was applied
    , factsKey :: KeyFacts
    -- ^ what signs
    , factsNames :: Names
    -- ^ the names of the view
    , factsWitnesses :: FilePath
    -- ^ the directory the witness files go to
    }

-- | The lines of the block, the last thing above the prompt.
beforeSigning :: Facts -> [Text]
beforeSigning facts =
    "before you sign:"
        : map
            ("  " <>)
            ( [ "transaction: " <> T.pack (hexText identity)
              | identity <- factsTransactions facts
              ]
                <> ["network: " <> networkName (factsMagic facts)]
                <> rulesLines (factsRules facts)
                <> keyLines facts
                <> [ "signing writes one witness file per transaction in "
                        <> plain (factsWitnesses facts)
                        <> " and sends nothing"
                   ]
            )

rulesLines :: Maybe (PinStatus, RuleSetPackage) -> [Text]
rulesLines = \case
    Nothing ->
        [ "warning: no rules applied: no application rules were checked; to have them checked, stop and name the approved package with --rules"
        ]
    Just (pin, package) ->
        identityLine pin package
            : [ "compare that identity with the one its publisher gave you, or pin it with --rules-identity"
              | pin == IdentityNotPinned
              ]

keyLines :: Facts -> [Text]
keyLines facts = case factsKey facts of
    PlainKey path address ->
        [ "key file: " <> plain path
        , "signing key: " <> said address
        ]
    SealedKey path label expectation ->
        [ "vault: " <> plain path <> identityOf label
        , "signing key: " <> expectedWords expectation
        ]
  where
    said = named (factsNames facts)
    expectedWords = \case
        Expected address ->
            "expected "
                <> said address
                <> otherNetwork address
                <> ", as your context layer records for this vault; only the opened vault proves it"
        Unknown labels ->
            "unknown until the vault is unlocked; it is then compared with the bundle's signers before anything is signed"
                <> recordedUnder labels
    otherNetwork address = case keyAddress address of
        Right (Addr network _ _)
            | network /= bundleNetwork ->
                ", an address of another network with the same key"
        _ -> ""
    bundleNetwork
        | factsMagic facts == mainnetMagic = Mainnet
        | otherwise = Testnet
    recordedUnder = \case
        [] -> ""
        labels ->
            "; your context layer records this vault under --vault-identity "
                <> T.intercalate ", " (map visibly labels)

{- | The prompt of a vault: the transactions by the start of their
identities, the network, the file name of the vault and the identity.
-}
signingPrompt :: Facts -> Text
signingPrompt facts =
    "Sign "
        <> transactions
        <> " on "
        <> shortNetworkName (factsMagic facts)
        <> " with "
        <> key
        <> "? Enter its passphrase, or Ctrl-C to refuse: "
  where
    short identity = T.take 8 (T.pack (hexText identity)) <> "…"
    listed = T.intercalate ", " (map short (factsTransactions facts))
    transactions = case factsTransactions facts of
        [_] -> listed
        several ->
            T.pack (show (length several))
                <> " transactions, "
                <> listed
                <> ","
    key = case factsKey facts of
        PlainKey path _ -> plain (takeFileName path)
        SealedKey path label _ ->
            plain (takeFileName path) <> identityOf label

{- | The refusal of a vault whose recorded address is no signer of the
bundle, made before any passphrase is asked.
-}
unlistedExpected :: Names -> FilePath -> Text -> Text
unlistedExpected names path address =
    "No matching signer. No witness written. The address recorded for the vault "
        <> plain path
        <> ", "
        <> named names address
        <> ", is not among the bundle's signers: check your role and the bundle with whoever sent it"

{- | The refusal of a vault that opened to another key than the one
recorded for it: the recorded address, then the address of the key.
-}
openedOtherKey :: Names -> FilePath -> Text -> Text -> Text
openedOtherKey names path expected held =
    "The vault opened to another key than expected. No witness written. Expected "
        <> named names expected
        <> ", as your context layer records; the vault "
        <> plain path
        <> " holds "
        <> named names held

-- | An address as the view writes it: its spelling, its name, its place.
named :: Names -> Text -> Text
named names address =
    either (const address) (addressNamed names) (keyAddress address)

identityOf :: Maybe Text -> Text
identityOf = foldMap ((", identity " <>) . visibly)

plain :: FilePath -> Text
plain = visibly . T.pack

-- | A path or a label on one line.
visibly :: Text -> Text
visibly = T.map onOneLine

{- | A character of a path or a label as written on a line: a space where
a control or a format character would move the cursor, hide text or
reorder it.
-}
onOneLine :: Char -> Char
onOneLine c
    | isControl c || hiding (generalCategory c) = ' '
    | otherwise = c
  where
    hiding category =
        category `elem` [Format, LineSeparator, ParagraphSeparator]
