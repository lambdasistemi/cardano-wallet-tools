{- |
Module      : Support.LocalOverlay
Description : Producers and oracles for the signer's own overlay specs
License     : Apache-2.0

What the local overlay specs compare against is obtained from a producer:
the key hash and the address of a key from the ledger and a bech32
encoder, the entities of an overlay from the graph library's own Turtle
reader, the digest of a file from the hash library. The overlay a signer
writes is built here in the layout of the registry's package overlay,
never by the command under test.
-}
module Support.LocalOverlay
    ( -- * Rule set packages
      applicationPackage
    , inertPackage
    , packageOverlayFixture
    , registryOverlayFixture

      -- * The overlay of a signer
    , payerOverlay
    , overlayFor
    , alsoDeclaring
    , entityOf
    , writeLocal
    , sha256Hex
    , withHexChanged

      -- * Reading an overlay
    , Entity (..)
    , entitiesOf
    , predicatesOf

      -- * Runs
    , signedWith
    , localArg
    , normalised
    , golden
    , overlayCommand
    , viewBeforePassphrase
    , cwtBinary
    , readsPassphraseAfter
    , LastRow (..)
    , normalisedRaw

      -- * What the program says
    , addOnlyRefusal
    , payerRefusal
    , localMark
    ) where

import Cardano.Tx.Shacl
    ( Literal (..)
    , Term (..)
    , Triple (..)
    , defaultLimits
    , graphTriples
    , readTurtleGraph
    )
import Control.Exception (IOException, try)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Support.Offline (cwtOn)
import Support.RuleRuns (signWith, vaultArgs)
import Support.Rules
    ( RuleSpec (..)
    , inertRule
    , noRules
    , writeRuleSet
    )
import Support.Wallet (Run)
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (hSetBinaryMode)
import System.Posix.Files (createNamedPipe)
import System.Posix.IO
    ( OpenMode (ReadWrite)
    , closeFd
    , defaultFileFlags
    , openFd
    )
import System.Process
    ( CreateProcess (..)
    , StdStream (..)
    , createProcess
    , getProcessExitCode
    , proc
    , terminateProcess
    , waitForProcess
    )
import System.Timeout (timeout)

-- * Rule set packages

-- | The overlay of the packages below: the application script, no payer.
packageOverlayFixture :: FilePath
packageOverlayFixture = "../local-overlay/package-overlay.ttl"

{- | The overlay of a registry in the layout the cardano-keri command
writes, as that repository committed it.
-}
registryOverlayFixture :: FilePath
registryOverlayFixture =
    "test/fixtures/local-overlay/registry-package-overlay.ttl"

{- | A package whose one rule is cardano-keri's "nothing but payments":
every output is at the payer or at the application script, by the labels
of the overlay. Its overlay names the application and no payer.
-}
applicationPackage :: FilePath -> IO FilePath
applicationPackage dir =
    writeRuleSet
        (dir </> "package")
        noRules
            { specShapes =
                ["packages/target-class-and-or/rules/nothing-but-payments.shacl.ttl"]
            , specEvidence = ["overlay"]
            , specOverlay = Just packageOverlayFixture
            }

{- | A package with the same overlay and a rule that never fires: what is
left is the view.
-}
inertPackage :: FilePath -> IO FilePath
inertPackage dir =
    writeRuleSet
        (dir </> "package")
        noRules
            { specShapes = [inertRule]
            , specEvidence = ["overlay"]
            , specOverlay = Just packageOverlayFixture
            }

-- * The overlay of a signer

prefixes :: [String]
prefixes =
    [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
    , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
    , "@prefix : <urn:signer:overlay#> ."
    ]

{- | An entity with a label and one identifier of a leaf type, in the
layout of the registry's package overlay: a named entity and a blank
identifier node of the same name.
-}
entityOf :: String -> String -> String -> ByteString -> [String]
entityOf node label leaf bytes =
    [ ""
    , ":" <> node <> " a cardano:Entity ;"
    , "  rdfs:label \"" <> label <> "\" ;"
    , "  cardano:hasIdentifier _:" <> node <> " ."
    , ""
    , "_:" <> node <> " a cardano:Identifier ;"
    , "  cardano:leafType \"" <> leaf <> "\" ;"
    , "  cardano:bytesHex \"" <> BC.unpack (B16.encode bytes) <> "\" ."
    ]

{- | The overlay of a signer whose payment key has this hash and whose
address is this text: the payer, and the same key labelled with the
address, as the registry's package overlay writes the payer.
-}
payerOverlay :: ByteString -> Text -> String
payerOverlay keyHash address =
    unlines $
        prefixes
            <> entityOf "signer_payer" "signer.payer" "PaymentKey" keyHash
            <> entityOf
                "signer_payer_address"
                (T.unpack address)
                "PaymentKey"
                keyHash

-- | An overlay with the statements given added to the text of another.
alsoDeclaring :: String -> [String] -> String
alsoDeclaring overlay more = overlay <> unlines ("" : more)

-- | An overlay of one entity with a label, a leaf type and bytes.
overlayFor :: String -> String -> ByteString -> String
overlayFor label leaf bytes =
    unlines (prefixes <> entityOf "mine" label leaf bytes)

-- | Write an overlay file in the directory; the path.
writeLocal :: FilePath -> FilePath -> String -> IO FilePath
writeLocal dir name text = do
    let path = dir </> name
    writeFile path text
    pure path

-- | The sha256 of the bytes, as lowercase hex.
sha256Hex :: ByteString -> String
sha256Hex = BC.unpack . B16.encode . BA.convert . hashWith SHA256

{- | The overlay with the last digit of the hex of the key hash changed,
everywhere it is written: the same overlay for another key.
-}
withHexChanged :: ByteString -> String -> String
withHexChanged keyHash =
    T.unpack . T.replace (T.pack hex) (T.pack changed) . T.pack
  where
    hex = BC.unpack (B16.encode keyHash)
    changed = init hex <> [if last hex == '0' then '1' else '0']

-- * Reading an overlay

-- | An entity of an overlay: its label and its identifiers.
data Entity = Entity
    { entityLabel :: Text
    , entityIdentifiers :: [(Text, Text)]
    -- ^ leaf type and bytes in hex, of each identifier
    }
    deriving stock (Eq, Ord, Show)

triplesOf :: ByteString -> IO [Triple]
triplesOf bytes =
    case readTurtleGraph defaultLimits "overlay.ttl" bytes of
        Left refusal -> fail ("not Turtle: " <> show refusal)
        Right graph -> pure (graphTriples graph)

cardanoVocab :: Text -> Term
cardanoVocab =
    Iri
        . ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
          )

{- | The entities a Turtle text declares, by the graph library's reader:
each with its label and the leaf type and bytes of its identifiers.
-}
entitiesOf :: ByteString -> IO [Entity]
entitiesOf bytes = do
    triples <- triplesOf bytes
    let rdfType =
            Iri "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
        label = Iri "http://www.w3.org/2000/01/rdf-schema#label"
        objects s p = [o | Triple s' p' o <- triples, s' == s, p' == p]
        literals s p = [literalLexical l | Lit l <- objects s p]
        entities =
            nub
                [ s
                | Triple s p o <- triples
                , p == rdfType
                , o == cardanoVocab "Entity"
                ]
    pure . sort $
        [ Entity
            l
            [ (leaf, hex)
            | node <- objects entity (cardanoVocab "hasIdentifier")
            , leaf <- literals node (cardanoVocab "leafType")
            , hex <- literals node (cardanoVocab "bytesHex")
            ]
        | entity <- entities
        , l <- literals entity label
        ]

-- | The predicates the statements of a Turtle text use.
predicatesOf :: ByteString -> IO [Text]
predicatesOf bytes = do
    triples <- triplesOf bytes
    pure (nub (sort [p | Triple _ (Iri p) _ <- triples]))

-- * Runs

-- | @cwt sign@ on the stage with the vault and the rule set package.
signedWith :: FilePath -> FilePath -> [String] -> IO Run
signedWith dir rules =
    signWith [("CWT_RULES", rules)] dir (vaultArgs dir)

-- | The option that names the overlay file.
localArg :: FilePath -> [String]
localArg path = ["--local-overlay", path]

{- | A run's standard error with the directory and the digest of the
overlay written as placeholders, so a golden does not depend on where it
was run.
-}
normalised :: FilePath -> String -> String -> String
normalised dir digest =
    unlines' . lines . normalisedRaw dir digest
  where
    unlines' = foldr (\l acc -> l <> "\n" <> acc) ""

{- | The same, with every byte kept: the end of the last line is as the
program wrote it.
-}
normalisedRaw :: FilePath -> String -> String -> String
normalisedRaw dir digest =
    replace digest "@SHA@" . replace dir "@DIR@"
  where
    replace needle with = go
      where
        n = length needle
        go [] = []
        go text@(c : rest)
            | not (null needle) && take n text == needle =
                with <> go (drop n text)
            | otherwise = c : go rest

-- | A committed golden of the view.
golden :: FilePath -> IO String
golden name = readFile ("test/fixtures/local-overlay" </> name)

{- | @cwt local-overlay@ on the stage: the signing key of the vault, a
passphrase on descriptor 3, the network magic given.
-}
overlayCommand :: FilePath -> [String] -> IO Run
overlayCommand dir args =
    cwtOn dir ("local-overlay" : args)

-- * What the program says

-- | The words of the refusal of a statement about a term of the package.
addOnlyRefusal :: String
addOnlyRefusal = "redefines a term the rule set package defines"

-- | The words of the refusal of a payment key that does not sign.
payerRefusal :: String
payerRefusal = "is not the key hash of a key this command signs with"

-- | What the view appends to a name that comes from the local overlay.
localMark :: String
localMark = " [local]"

{- | @cwt@ run with a passphrase descriptor that nothing ever writes to: the
lines it printed on standard error until it said nothing more for three
seconds, and whether it was still running then, which is a program waiting
for the passphrase. Every line in the first part was printed before the
passphrase was asked for, because the program could not go past it.
-}
viewBeforePassphrase
    :: FilePath
    -> FilePath
    -> [(String, String)]
    -> [String]
    -> IO (String, Bool)
viewBeforePassphrase dir exe added args = do
    let fifo = dir </> "never-written"
    createNamedPipe fifo 0o600
    -- held open for reading and writing, so that opening it for reading
    -- does not wait and reading from it never ends
    held <- openFd fifo ReadWrite defaultFileFlags
    inherited <- getEnvironment
    (_, _, Just err, handle) <-
        createProcess
            ( proc
                "sh"
                ( ["-c", "exec \"$0\" \"$@\" 3<" <> fifo, exe]
                    <> args
                )
            )
                { env = Just (added <> inherited)
                , std_in = NoStream
                , std_out = NoStream
                , std_err = CreatePipe
                }
    hSetBinaryMode err True
    let readBytes seen =
            timeout 3_000_000 (try @IOException (BC.hGetSome err 4096)) >>= \case
                Just (Right chunk) | not (BC.null chunk) -> readBytes (seen <> chunk)
                _ -> pure seen
    printed <- BC.unpack <$> readBytes ""
    waiting <- (== Nothing) <$> getProcessExitCode handle
    terminateProcess handle
    _ <- waitForProcess handle
    closeFd held
    pure (printed, waiting)

-- | The @cwt@ the tests run, as the path the shell finds.
cwtBinary :: IO FilePath
cwtBinary = do
    found <- findExecutable "cwt"
    maybe (fail "cwt is not on the path") pure found

{- | A stand-in for a program that prints the lines of a file to standard
error, all but the last one, then waits for the passphrase descriptor, then
prints the last one: the program the view-order check must refuse. The
last row may also come before the wait but without its newline, which the
check must refuse too; or whole, which it must accept. Run it as @sh@ with
the path it returns and the file.
-}
readsPassphraseAfter :: FilePath -> LastRow -> IO FilePath
readsPassphraseAfter dir lastRow = do
    let script = dir </> (show lastRow <> ".sh")
        lastLine = "tail -n 1 \"$1\" >&2"
    writeFile script . unlines $
        [ "n=$(wc -l < \"$1\")"
        , "head -n $((n - 1)) \"$1\" >&2"
        ]
            <> [lastLine | lastRow == Whole]
            <> ["printf '%s' \"$(tail -n 1 \"$1\")\" >&2" | lastRow == Unterminated]
            <> ["read ignored <&3"]
            <> [lastLine | lastRow == Late]
    pure script

-- | When the stand-in prints the last row of the file.
data LastRow
    = -- | before it reads the passphrase descriptor, with its newline
      Whole
    | -- | before it reads the passphrase descriptor, without its newline
      Unterminated
    | -- | after it reads the passphrase descriptor
      Late
    deriving stock (Eq, Show)
