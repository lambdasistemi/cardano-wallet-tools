{- |
Module      : Cardano.Wallet.Tools.Wallet.ContextSignSpec
Description : What sign and bundle check do with a committed layer
License     : Apache-2.0

The layer is written and committed by hand, with the identity the test
computes from the files, so these specs judge @sign@ and @bundle check@
without trusting @cwt context commit@. Every run is a process on a home
of its own; a refusal is checked to have left the passphrase unread.
-}
module Cardano.Wallet.Tools.Wallet.ContextSignSpec (spec) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..), encodeBundle)
import Control.Exception (finally)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.List
    ( find
    , intercalate
    , isInfixOf
    , isPrefixOf
    , isSuffixOf
    , nub
    )
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Support.BeforeSigning (asBefore)
import Support.Context
import Support.Ledger
import Support.LocalOverlay (applicationPackage)
import Support.Offline
    ( BundleTx (..)
    , bundleTransactions'
    , readWitnessFile
    , witnessVerifies
    , writeVaultOf
    )
import Support.RuleRuns (allKeep, lastBreaks, writeBundle)
import Support.Rules (outputTo, paying, withOutputs)
import Support.SignView (treasuryBundleFile)
import Support.Wallet (Run (..))
import System.Directory
    ( createDirectoryIfMissing
    , listDirectory
    , makeAbsolute
    , removeDirectoryRecursive
    , removeFile
    , removePathForcibly
    , renameFile
    )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files
    ( createNamedPipe
    , createSymbolicLink
    , setFileMode
    )
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck qualified as QC
import Test.QuickCheck.Monadic (assert, monadicIO, monitor, run)

spec :: Spec
spec = describe
    "Cardano.Wallet.Tools.Wallet.Command.Sign: the committed layer"
    $ do
        noLayer
        committedOnly
        layerFormat
        contextLine
        pinSelection
        rulesApplied
        beforeTheBundle
        identitySettingKept
        ownKeys
        localOverlayKept
        notReading
        treasuryStory
        onlyAbsentIsAbsent
        disclosedBeforeRefusal
        namesFromTheLayer

-- * Helpers

vault :: String
vault = "fixed.age"

-- | @sign@ with the fixed key's vault.
sign :: Stage -> [(String, String)] -> [String] -> IO PassRun
sign stage environment extra =
    signAt stage environment (signArgs vault extra)

-- | The fixed key's own declaration, as a @self.ttl@ text.
declaring :: [(String, String)] -> String
declaring entities =
    unlines $
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix : <urn:test:self#> ."
        ]
            <> concat
                [ [ ":" <> node <> " a cardano:Entity ;"
                  , "  rdfs:label \"" <> label <> "\" ;"
                  , "  cardano:hasIdentifier _:" <> node <> " ."
                  , "_:" <> node <> " a cardano:Identifier ;"
                  , "  cardano:leafType \"PaymentKey\" ;"
                  , "  cardano:bytesHex \"" <> hex <> "\" ."
                  ]
                | (index', (label, hex)) <- zip [1 :: Int ..] entities
                , let node = "e" <> show index'
                ]

fixedHash :: String
fixedHash = hexOf (keyHashBytes fixedKey)

-- | A refusal of @sign@ before any key: status 25 and nothing done.
refusedEarly :: Stage -> [String] -> PassRun -> Expectation
refusedEarly stage pieces result = do
    let Run code out err = passRun result
    (code, out) `shouldBe` (ExitFailure 25, "")
    forM_ pieces $ \piece -> err `shouldSatisfy` isInfixOf piece
    untouched result
    witnessesOf stage `shouldReturn` []

-- | A refusal of @bundle check@: status 22 and no verdict.
refusedByCheck' :: [String] -> Run -> Expectation
refusedByCheck' pieces (Run code out err) = do
    (code, out) `shouldBe` (ExitFailure 22, "")
    forM_ pieces $ \piece -> err `shouldSatisfy` isInfixOf piece

-- | Both commands refuse, before any key, naming every piece.
bothRefuse
    :: Stage -> [(String, String)] -> [String] -> [String] -> Expectation
bothRefuse stage environment extra pieces = do
    sign stage environment extra >>= refusedEarly stage pieces
    checkAt stage environment extra >>= refusedByCheck' pieces

witnessesOf :: Stage -> IO [FilePath]
witnessesOf stage =
    filter (".witness" `isSuffixOf`) <$> listDirectory (stageDir stage)

-- | A signed run: status 0, the passphrase read, one witness for each.
signedAll :: Stage -> PassRun -> Expectation
signedAll stage result = do
    let Run code _ err = passRun result
    (code, err) `shouldSatisfy` ((== ExitSuccess) . fst)
    consumed result
    length <$> witnessesOf stage `shouldReturn` length allKeep
    witnesses' <- witnessesOf stage
    mapM_ (removeFile . (stageDir stage </>)) witnesses'

contextOf :: Stage -> String -> String
contextOf stage identity =
    "context: " <> stageLayer stage <> " " <> identity <> " committed"

-- * No layer

noLayer :: Spec
noLayer = describe "no-layer" $ do
    it "says no context is in use, and everything else is as before" $
        keyedStage $ \stage -> do
            checked <- checkAt stage [] []
            runExit checked `shouldBe` ExitSuccess
            take 2 (errLines checked)
                `shouldBe` ["no rules applied", "context: none in use"]
            result <- sign stage [] []
            drop 1 (take 3 (errLines (passRun result)))
                `shouldBe` ["no rules applied", "context: none in use"]
            signedAll stage result
    it "refuses a layer named by flag, variable or key that is not there" $
        keyedStage $ \stage -> do
            bothRefuse stage [] ["--context", "nowhere"] ["nowhere"]
            bothRefuse stage [("CWT_CONTEXT", "nowhere-v")] [] ["nowhere-v"]
            appendConfig stage "context: nowhere-k"
            bothRefuse stage [] [] ["nowhere-k"]
    it
        "refuses a committed identity whose layer is not there, naming both"
        $ keyedStage
        $ \stage -> do
            let identity = "sha256:" <> replicate 64 'b'
            appendConfig stage ("context-identity: " <> identity)
            bothRefuse stage [] [] [stageLayer stage, identity]
    it "finds a layer in the default place of the home" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            identity <- commitByHand stage (stageLayer stage)
            checked <- checkAt stage [] []
            errLines checked `shouldSatisfy` elem (contextOf stage identity)

-- * Committed only

committedOnly :: Spec
committedOnly = describe "committed-only" $ do
    it "refuses a layer never committed, naming cwt context commit" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            bothRefuse stage [] [] ["cwt context commit"]
    it "refuses a changed layer, naming each file added, changed, removed" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            writeFile (stageLayer stage </> "old.txt") "o\n"
            _ <- commitByHand stage (stageLayer stage)
            removeFile (stageLayer stage </> "old.txt")
            writeFile (stageLayer stage </> "new.txt") "n\n"
            appendFile (stageLayer stage </> "self.ttl") "# c\n"
            bothRefuse
                stage
                []
                []
                ["added new.txt", "changed self.ttl", "removed old.txt"]
    it "refuses a baseline that is not the listing of its identity" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            identity <- commitByHand stage (stageLayer stage)
            appendFile (baselinePath stage identity) "x\n"
            bothRefuse stage [] [] [baselinePath stage identity]
    it "needs no baseline when nothing changed, and says so when it did" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            identity <- commitByHand stage (stageLayer stage)
            removeFile (baselinePath stage identity)
            checked <- checkAt stage [] []
            errLines checked `shouldSatisfy` elem (contextOf stage identity)
            appendFile (stageLayer stage </> "self.ttl") "# c\n"
            bothRefuse stage [] [] ["cannot be named"]

-- * The format of a layer

-- | A layer whose @context.json@ is the text, committed by hand.
withJson :: String -> (Stage -> IO a) -> IO a
withJson json action = keyedStage $ \stage -> do
    createDirectoryIfMissing True (stageLayer stage)
    writeFile (stageLayer stage </> "context.json") json
    writeFile (stageLayer stage </> "self.ttl") ""
    _ <- commitByHand stage (stageLayer stage)
    action stage

pinText :: String -> String -> String
pinText name directory =
    "{\"name\":\""
        <> name
        <> "\",\"identity\":\"sha256:"
        <> replicate 64 'a'
        <> "\",\"directory\":\""
        <> directory
        <> "\"}"

recordText :: String -> String -> String
recordText path address =
    "{\"vault\":\"" <> path <> "\",\"address\":\"" <> address <> "\"}"

document :: [String] -> [String] -> String -> String
document pins vaults extra =
    "{\"format\":1,\"packages\":["
        <> commas pins
        <> "],\"vaults\":["
        <> commas vaults
        <> "]"
        <> extra
        <> "}\n"
  where
    commas = intercalate ","

ownAddress :: String
ownAddress = T.unpack (addressText (addressOf fixedKey))

refusedDocuments :: [(String, String, [String])]
refusedDocuments =
    [
        ( "another format"
        , "{\"format\":2,\"packages\":[],\"vaults\":[]}"
        , ["format", "2"]
        )
    , ("no format", "{\"packages\":[],\"vaults\":[]}", ["format"])
    , ("no packages", "{\"format\":1,\"vaults\":[]}", ["packages"])
    , ("no vaults", "{\"format\":1,\"packages\":[]}", ["vaults"])
    , ("an unknown key", document [] [] ",\"extra\":1", ["extra"])
    , ("a key given twice", document [] [] ",\"vaults\":[]", ["vaults"])
    ,
        ( "an unknown key in a pin"
        , document
            [ init (pinText "a" "/d") <> ",\"colour\":1}"
            ]
            []
            ""
        , ["colour"]
        )
    ,
        ( "a key given twice in a pin"
        , document [init (pinText "a" "/d") <> ",\"name\":\"b\"}"] [] ""
        , ["name"]
        )
    ,
        ( "an unknown key in a vault record"
        , document [] [init (recordText "/v" ownAddress) <> ",\"note\":1}"] ""
        , ["note"]
        )
    ,
        ( "two pins of one name"
        , document [pinText "a" "/d", pinText "a" "/e"] [] ""
        , ["the package a is there twice"]
        )
    ,
        ( "a relative package path"
        , document [pinText "a" "d/e"] [] ""
        , ["the path d/e is not absolute"]
        )
    ,
        ( "a relative vault path"
        , document [] [recordText "v.age" ownAddress] ""
        , ["the path v.age is not absolute"]
        )
    ,
        ( "one vault and label twice"
        , document
            []
            [recordText "/v" ownAddress, recordText "/v" ownAddress]
            ""
        , ["the vault record /v is there twice"]
        )
    ,
        ( "an address that does not pay to a key"
        , document [] [recordText "/v" "addr_test1nope"] ""
        , ["addr_test1nope"]
        )
    ,
        ( "a malformed identity"
        , document
            ["{\"name\":\"a\",\"identity\":\"sha256:zz\",\"directory\":\"/d\"}"]
            []
            ""
        , ["sha256:zz"]
        )
    ]

layerFormat :: Spec
layerFormat = describe "layer-format" $ do
    forM_ refusedDocuments $ \(what, json, pieces) ->
        it ("refuses " <> what <> ", naming it") $
            withJson json $
                \stage -> bothRefuse stage [] [] pieces
    it "accepts reserved fields of any value and two labels of one vault"
        $ withJson
            ( document
                []
                [ "{\"vault\":\"/v\",\"vaultIdentity\":\"a\",\"address\":\""
                    <> ownAddress
                    <> "\"}"
                , "{\"vault\":\"/v\",\"vaultIdentity\":\"b\",\"address\":\""
                    <> ownAddress
                    <> "\"}"
                ]
                ",\"chainBackend\":{\"k\":1,\"k\":2},\"locknessAnchors\":[null]"
            )
        $ \stage -> do
            checked <- checkAt stage [] []
            (runExit checked, runErr checked)
                `shouldSatisfy` ((== ExitSuccess) . fst)
    it "own-keys-file: refuses a layer without self.ttl" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            removeFile (stageLayer stage </> "self.ttl")
            _ <- commitByHand stage (stageLayer stage)
            bothRefuse stage [] [] ["self.ttl"]
    it "own-keys-file: refuses what --local-overlay refuses" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] "this is not turtle\n"
            _ <- commitByHand stage (stageLayer stage)
            bothRefuse stage [] [] ["self.ttl"]
    forM_ ["names.ttl", "rules"] $ \reserved ->
        it ("reserved-paths: refuses " <> reserved <> " by name") $
            keyedStage $ \stage -> do
                writeLayer (stageLayer stage) [] ""
                writeFile (stageLayer stage </> reserved) "x\n"
                _ <- commitByHand stage (stageLayer stage)
                bothRefuse stage [] [] [reserved, "does not read", "newer"]
    it "reserved-paths: accepts other files and directories, unused" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            createDirectoryIfMissing True (stageLayer stage </> "d")
            writeFile (stageLayer stage </> "d" </> "n.md") "n\n"
            writeFile (stageLayer stage </> "rules.bak") "n\n"
            identity <- commitByHand stage (stageLayer stage)
            checked <- checkAt stage [] []
            errLines checked `shouldSatisfy` elem (contextOf stage identity)
    it "one-read: refuses a link in the layer" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            createSymbolicLink "self.ttl" (stageLayer stage </> "also.ttl")
            appendConfig stage ("context-identity: sha256:" <> replicate 64 '0')
            bothRefuse stage [] [] ["also.ttl"]
    it "one-read: refuses a named pipe in the layer" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            createNamedPipe (stageLayer stage </> "pipe") 0o600
            appendConfig stage ("context-identity: sha256:" <> replicate 64 '0')
            bothRefuse stage [] [] ["pipe"]
    it "committed-identity: refuses a value that is not sha256 and 64 hex" $
        keyedStage $ \stage -> do
            appendConfig stage "context-identity: sha256:ABC"
            checked <- checkAt stage [] []
            runExit checked `shouldNotBe` ExitSuccess
            runErr checked `shouldSatisfy` isInfixOf "context-identity"
    it "committed-identity: has no flag and no variable" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            identity <- identityOf' (stageLayer stage)
            flagged <- checkAt stage [] ["--context-identity", identity]
            runExit flagged `shouldBe` ExitFailure 1
            bothRefuse
                stage
                [("CWT_CONTEXT_IDENTITY", identity)]
                []
                ["cwt context commit"]

-- * The context line

contextLine :: Spec
contextLine = describe "context-line" $ do
    it "comes after the rule set line and before the local overlay line" $
        keyedStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer (stageLayer stage) [pin] ""
            identity <- commitByHand stage (stageLayer stage)
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("me", fixedHash)])
            let extra = ["--local-overlay", "local.ttl"]
                ordered out = do
                    let ls = lines out
                        at prefix =
                            [n | (n, l) <- zip [0 :: Int ..] ls, prefix `isPrefixOf` l]
                    case ( at "rule set: "
                         , at "context: "
                         , at "local overlay: local.ttl sha256:"
                         ) of
                        ([r], [c], [l]) -> do
                            (r < c, c < l) `shouldBe` (True, True)
                            ls !! c `shouldBe` contextOf stage identity
                        other -> expectationFailure (show (other, ls))
            checked <- checkAt stage [] extra
            ordered (runErr checked)
            result <- sign stage [] extra
            ordered (runErr (passRun result))
    it "shows the directory as it was named" $
        keyedStage $ \stage -> do
            writeLayer (stageDir stage </> "mine") [] ""
            identity <- commitByHand stage (stageDir stage </> "mine")
            checked <- checkAt stage [] ["--context", "mine"]
            errLines checked
                `shouldSatisfy` elem ("context: mine " <> identity <> " committed")
    it "is printed with the rules' refusal of sign" $
        keyedStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer (stageLayer stage) [pin] ""
            identity <- commitByHand stage (stageLayer stage)
            writeBundle (stageDir stage) [paying 3 5_000_000]
            result <- sign stage [] []
            refusedEarly stage [contextOf stage identity] result

-- * Absent means that nothing has the name

-- | Both commands refuse naming every piece, and no passphrase is read.
bothStop :: Stage -> [String] -> Expectation
bothStop stage pieces = do
    result <- sign stage [] []
    checked <- checkAt stage [] []
    forM_ [passRun result, checked] $ \refused -> do
        (runExit refused, runOut refused)
            `shouldSatisfy` ((/= ExitSuccess) . fst)
        forM_ pieces $ \piece ->
            runErr refused `shouldSatisfy` isInfixOf piece
    untouched result
    witnessesOf stage `shouldReturn` []

-- | A layer committed away from the default place, named by a key.
namedByKey :: Stage -> IO String
namedByKey stage = do
    writeLayer (stageDir stage </> "elsewhere") [] ""
    identity <- commitByHand stage (stageDir stage </> "elsewhere")
    appendConfig stage ("context: " <> stageDir stage </> "elsewhere")
    pure identity

onlyAbsentIsAbsent :: Spec
onlyAbsentIsAbsent = describe "only an absent file is absent" $ do
    it "refuses a configuration file it may not look at" $
        keyedStage $ \stage -> do
            boundByPermissions
            _ <- namedByKey stage
            let closed = stageDir stage </> "closed"
            createDirectoryIfMissing True closed
            renameFile (stageConfig stage) (closed </> "cwt.yaml")
            createSymbolicLink (closed </> "cwt.yaml") (stageConfig stage)
            setFileMode closed 0o000
            bothStop stage [stageConfig stage]
                `finally` setFileMode closed 0o700
    it "refuses a configuration file that is a link with no target" $
        keyedStage $ \stage -> do
            createDirectoryIfMissing True (stageConfigDir stage)
            createSymbolicLink
                (stageDir stage </> "gone.yaml")
                (stageConfig stage)
            bothStop stage [stageConfig stage]
    it "refuses a configuration directory that is a link with no target" $
        keyedStage $ \stage -> do
            createDirectoryIfMissing True (stageXdg stage)
            removePathForcibly (stageConfigDir stage)
            createSymbolicLink
                (stageDir stage </> "gone")
                (stageConfigDir stage)
            bothStop stage [stageConfigDir stage]
    it "refuses a baseline directory that is a link with no target" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            identity <- commitByHand stage (stageLayer stage)
            let baselines = stageConfigDir stage </> "context-baseline"
            removeDirectoryRecursive baselines
            createSymbolicLink (stageDir stage </> "gone") baselines
            bothStop stage [baselinePath stage identity]
    it "reads no configuration below a plain file or a device" $
        keyedStage $ \stage -> do
            let file = stageDir stage </> "plain"
            writeFile file ""
            forM_ ["/dev/null", file] $ \home -> do
                checked <-
                    checkAt stage [("XDG_CONFIG_HOME", home)] []
                (runExit checked, runErr checked)
                    `shouldSatisfy` ((== ExitSuccess) . fst)
                errLines checked
                    `shouldSatisfy` elem "context: none in use"
    it "reads a configuration file with comments only as an empty one" $
        keyedStage $ \stage -> do
            createDirectoryIfMissing True (stageConfigDir stage)
            writeFile (stageConfig stage) "# nothing set\n"
            checked <- checkAt stage [] []
            (runExit checked, runErr checked)
                `shouldSatisfy` ((== ExitSuccess) . fst)

-- * What was disclosed before a refusal still is

disclosedBeforeRefusal :: Spec
disclosedBeforeRefusal = describe "no-layer: before a refusal" $ do
    let missing = ["--rules", "rules-a", "--local-overlay", "gone.ttl"]
        refusal = "cwt: cannot read the local overlay file: gone.ttl"
        named stage = do
            pin <- namedPackage (stageDir stage) "rules-a"
            pure ("rule set: rules-a 1.0.0 " <> pinIdentity pin)
    it "bundle check says which package it read, then why it stops" $
        keyedStage $ \stage -> do
            line' <- named stage
            checked <- checkAt stage [] missing
            runExit checked `shouldBe` ExitFailure 22
            case errLines checked of
                [first', second', last'] -> do
                    first' `shouldSatisfy` isPrefixOf line'
                    second' `shouldBe` "context: none in use"
                    -- bundle check writes its refusal line without the name
                    last' `shouldBe` drop (length ("cwt: " :: String)) refusal
                other -> expectationFailure (unlines other)
    it "sign says why it stops, and nothing before, as without a layer" $
        keyedStage $ \stage -> do
            _ <- named stage
            result <- sign stage [] missing
            runExit (passRun result) `shouldBe` ExitFailure 25
            errLines (passRun result) `shouldBe` [refusal]
            untouched result

-- * Which package is applied

-- | Where the rules setting comes from.
data Source = Flag | Variable | Key
    deriving stock (Eq, Show)

sources :: [Source]
sources = [Flag, Variable, Key]

{- | The packages of a selection stage: two the layer pins in directories
away from the working directory, a copy of the first and one of its own,
all four with a payment rule.
-}
data Packages = Packages
    { pinA :: PinEntry
    , pinB :: PinEntry
    , copyA :: PinEntry
    , unpinned :: PinEntry
    }

makePackages :: Stage -> IO Packages
makePackages stage = do
    createDirectoryIfMissing True (stageDir stage </> "store")
    a <- namedPackage (stageDir stage </> "store") "rules-a"
    b <- namedPackage (stageDir stage </> "store") "rules-b"
    copyTree (pinDirectory a) (stageDir stage </> "copy-of-a")
    u <- namedPackage (stageDir stage) "rules-u"
    pure $
        Packages
            a
            b
            a{pinDirectory = stageDir stage </> "copy-of-a"}
            u

withSelection :: Int -> (Stage -> Packages -> IO a) -> IO a
withSelection count action = keyedStage $ \stage -> do
    packages <- makePackages stage
    writeLayer
        (stageLayer stage)
        (take count [pinA packages, pinB packages])
        ""
    _ <- commitByHand stage (stageLayer stage)
    action stage packages

-- | What a cell of the table says happens.
data Outcome
    = NoneApplied
    | Applied String Bool
    | Refused [String]
    deriving stock (Eq, Show)

-- | Run both commands with the rules setting from the source.
runCell
    :: Stage -> Source -> Maybe String -> [String] -> Outcome -> Expectation
runCell stage source value extra outcome = do
    (environment, flags) <- case (value, source) of
        (Nothing, _) -> pure ([], [])
        (Just v, Flag) -> pure ([], ["--rules", v])
        (Just v, Variable) -> pure ([("CWT_RULES", v)], [])
        (Just v, Key) -> do
            appendConfig stage ("rules: " <> BLC.unpack (encode v))
            pure ([], [])
    let args = flags <> extra
    case outcome of
        Refused pieces -> bothRefuse stage environment args pieces
        _ -> do
            checked <- checkAt stage environment args
            runExit checked `shouldBe` ExitSuccess
            expect (errLines checked)
            result <- sign stage environment args
            expect (errLines (passRun result))
            signedAll stage result
  where
    expect ls = case outcome of
        NoneApplied -> ls `shouldSatisfy` elem "no rules applied"
        Applied identity matched ->
            ls
                `shouldSatisfy` any
                    ( \l ->
                        "rule set: " `isPrefixOf` l
                            && identity `isInfixOf` l
                            && ( if matched
                                    then ", identity matched"
                                    else ", identity not pinned"
                               )
                                `isInfixOf` l
                    )
        Refused _ -> pure ()

-- | The five columns of the table.
data Column
    = NoRulesSetting
    | PinnedName
    | PinnedCopy
    | UnpinnedDirectory
    | ChangedOrMissing
    deriving stock (Eq, Show)

cellOf :: Int -> Column -> Packages -> (Maybe String, Outcome)
cellOf pins column p = case (pins, column) of
    (0, NoRulesSetting) -> (Nothing, NoneApplied)
    (0, PinnedName) ->
        (Just "store/rules-a", Applied (pinIdentity (pinA p)) False)
    (0, PinnedCopy) ->
        (Just "copy-of-a", Applied (pinIdentity (pinA p)) False)
    (_, UnpinnedDirectory)
        | pins == 0 ->
            (Just "rules-u", Applied (pinIdentity (unpinned p)) False)
        | otherwise ->
            (Just "rules-u", Refused [pinIdentity (unpinned p)])
    (1, NoRulesSetting) -> (Nothing, Applied (pinIdentity (pinA p)) True)
    (2, NoRulesSetting) -> (Nothing, Refused ["rules-a", "rules-b"])
    (_, PinnedName) -> (Just "rules-a", Applied (pinIdentity (pinA p)) True)
    (_, PinnedCopy) -> (Just "copy-of-a", Applied (pinIdentity (pinA p)) True)
    (_, ChangedOrMissing) ->
        (Just "rules-a", Refused ["rules-a", pinDirectory (pinA p)])
    (n, c) -> error ("no cell " <> show (n, c))

pinSelection :: Spec
pinSelection = describe "pin-selection" $ do
    forM_ [0, 1, 2] $ \pins ->
        forM_
            [NoRulesSetting, PinnedName, PinnedCopy, UnpinnedDirectory]
            $ \column ->
                forM_ (if column == NoRulesSetting then [Flag] else sources) $
                    \source ->
                        it (show pins <> " pins, " <> show column <> " by " <> show source) $
                            withSelection pins $ \stage packages -> do
                                let (value, outcome) = cellOf pins column packages
                                runCell stage source value [] outcome
    forM_ [1, 2] $ \pins ->
        forM_ sources $ \source -> do
            it (show pins <> " pins, a changed pinned package by " <> show source) $
                withSelection pins $ \stage packages -> do
                    appendFile
                        (pinDirectory (pinA packages) </> "rule-set.json")
                        "\n"
                    let (value, outcome) = cellOf pins ChangedOrMissing packages
                    runCell stage source value [] outcome
            it (show pins <> " pins, a missing pinned package by " <> show source) $
                withSelection pins $ \stage packages -> do
                    removeDirectoryRecursive (pinDirectory (pinA packages))
                    let (value, outcome) = cellOf pins ChangedOrMissing packages
                    runCell stage source value [] outcome
    it "refuses one pin's changed package when no rules are set" $
        withSelection 1 $ \stage packages -> do
            removeDirectoryRecursive (pinDirectory (pinA packages))
            bothRefuse stage [] [] ["rules-a", pinDirectory (pinA packages)]
    it "applies the pinned name even beside a directory of that name" $
        withSelection 1 $ \stage packages -> do
            copyTree
                (pinDirectory (unpinned packages))
                (stageDir stage </> "rules-a")
            runCell
                stage
                Flag
                (Just "rules-a")
                []
                (Applied (pinIdentity (pinA packages)) True)
            runCell
                stage
                Flag
                (Just "./rules-a")
                []
                (Refused [pinIdentity (unpinned packages)])
    it "refuses one pin's package edited in place when no rules are set" $
        withSelection 1 $ \stage packages -> do
            appendFile (pinDirectory (pinA packages) </> "rule-set.json") "\n"
            bothRefuse stage [] [] ["rules-a", pinDirectory (pinA packages)]
    forM_ sources $ \source ->
        it
            ( "applies the second of two pins when it is named, by " <> show source
            )
            $ withSelection 2
            $ \stage packages ->
                runCell
                    stage
                    source
                    (Just "rules-b")
                    []
                    (Applied (pinIdentity (pinB packages)) True)
    it
        "says identity matched for a pinned package, and not pinned without"
        $ forM_
            [ (1, [], "identity matched")
            , (1, ["--rules", "rules-a"], "identity matched")
            , (1, ["--rules", "store/rules-a"], "identity matched")
            , (0, ["--rules", "store/rules-a"], "identity not pinned")
            ]
        $ \(pins, named, said) ->
            withSelection pins $ \stage packages -> do
                let start =
                        "rule set: rules-a 1.0.0 "
                            <> pinIdentity (pinA packages)
                            <> ", "
                            <> said
                checked <- checkAt stage [] named
                result <- sign stage [] named
                -- bundle check goes on with the vocabulary
                errLines checked
                    `shouldSatisfy` any (isPrefixOf (start <> ", "))
                errLines (passRun result) `shouldSatisfy` elem start
    invariant

-- | What the rules setting of the property names.
data Setting
    = Unset
    | Name String
    | Directory String
    deriving stock (Show)

invariant :: Spec
invariant = modifyMaxSuccess (const 40) $ do
    prop
        "a layer with pins never applies an identity that is not pinned"
        $ QC.forAll scenario
        $ \(pins, setting, identity, source) -> monadicIO $ do
            (applied, pinned, ran, wanted) <- run $ keyedStage $ \stage -> do
                p <- makePackages stage
                c <- namedPackage (stageDir stage </> "store") "rules-c"
                let pinnable = [pinA p, pinB p, c]
                    chosen = map (pinnable !!) pins
                writeLayer (stageLayer stage) chosen ""
                _ <- commitByHand stage (stageLayer stage)
                let value = case setting of
                        Unset -> Nothing
                        Name n -> Just n
                        Directory "u" -> Just (pinDirectory (unpinned p))
                        Directory "copy" -> Just (pinDirectory (copyA p))
                        Directory d -> Just ("store/" <> d)
                    pinArgs = case identity of
                        Nothing -> []
                        Just i ->
                            [ "--rules-identity"
                            , pinIdentity ((pinnable <> [unpinned p]) !! i)
                            ]
                (environment, flags) <- case (value, source) of
                    (Nothing, _) -> pure ([], [])
                    (Just v, Flag) -> pure ([], ["--rules", v])
                    (Just v, Variable) -> pure ([("CWT_RULES", v)], [])
                    (Just v, Key) -> do
                        appendConfig stage ("rules: " <> BLC.unpack (encode v))
                        pure ([], [])
                checked <- checkAt stage environment (flags <> pinArgs)
                let applied =
                        [ w
                        | l <- errLines checked
                        , "rule set: " `isPrefixOf` l
                        , w <- words l
                        , "sha256:" `isPrefixOf` w
                        ]
                pure
                    ( map (filter (/= ',')) applied
                    , map pinIdentity chosen
                    , (runExit checked, runErr checked)
                    , asked p chosen (pinnable, setting)
                    )
            monitor (QC.counterexample (show (applied, pinned, ran)))
            assert (all (\a -> Just a == wanted) applied)
            unless (null pins) $
                assert $
                    fst ran == ExitFailure 22
                        || fst ran == ExitFailure 1
                        || (not (null applied) && all (`elem` pinned) applied)
            when (null pins) $
                assert (fst ran `elem` [ExitSuccess, ExitFailure 22, ExitFailure 1])
  where
    -- the identity of the package the setting asks for, when it asks for one
    asked p chosen (pinnable, setting) = case setting of
        Unset -> case chosen of
            [one] -> Just (pinIdentity one)
            _ -> Nothing
        Name n -> pinIdentity <$> find ((== n) . pinName) chosen
        Directory "u" -> Just (pinIdentity (unpinned p))
        Directory "copy" -> Just (pinIdentity (copyA p))
        Directory d -> pinIdentity <$> find ((== d) . pinName) pinnable
    scenario = do
        count <- QC.choose (0, 3)
        pins <- take count <$> QC.shuffle [0, 1, 2]
        setting <-
            QC.elements $
                [Unset]
                    <> map Name ["rules-a", "rules-b", "rules-c", "rules-z"]
                    <> map Directory ["rules-a", "rules-b", "u", "copy"]
        identity <-
            QC.frequency [(3, pure Nothing), (2, Just <$> QC.choose (0, 3))]
        source <- QC.elements sources
        pure (nub pins, setting, identity, source)

-- * What the applied rules read

-- | The words of the rule refusing an output at a stranger.
neitherPayer :: String
neitherPayer = "neither the payer nor the application script"

-- | A pin of the package whose outputs must be at the payer or a script.
payerPackage :: Stage -> IO PinEntry
payerPackage stage = do
    directory <- applicationPackage (stageDir stage </> "application")
    identity <- identityOf' directory
    pure (PinEntry "rules-under-test" identity directory)

-- | Three transactions paying these keys and the application script.
paying' :: [SignKeyDSIGN Ed25519DSIGN] -> [ConwayTx]
paying' keys =
    [ withOutputs n $
        [outputTo (addressOf key) 20_000_000 | key <- keys]
            <> [scriptOutput 7]
    | n <- [1, 2, 3]
    ]

-- | A committed layer pinning that package, with this @self.ttl@.
payerStage :: Stage -> String -> IO ()
payerStage stage own = do
    pin <- payerPackage stage
    writeLayer (stageLayer stage) [pin] own
    _ <- commitByHand stage (stageLayer stage)
    pure ()

-- | Both commands accept, and @sign@ witnesses every transaction.
bothAccept :: Stage -> Expectation
bothAccept stage = do
    checked <- checkAt stage [] []
    (runExit checked, runErr checked)
        `shouldSatisfy` ((== ExitSuccess) . fst)
    sign stage [] [] >>= signedAll stage

rulesApplied :: Spec
rulesApplied = describe "the applied rules read the pin and self.ttl" $ do
    it "runs the pinned package's rules, in both commands" $
        keyedStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer (stageLayer stage) [pin] ""
            identity <- commitByHand stage (stageLayer stage)
            writeBundle (stageDir stage) lastBreaks
            bothRefuse stage [] [] [contextOf stage identity, "under 10 ada"]
    it "accepts outputs at the key self.ttl declares as the payer" $
        keyedStage $ \stage -> do
            payerStage stage (declaring [("signer.payer", fixedHash)])
            writeBundle (stageDir stage) (paying' [fixedKey])
            bothAccept stage
    it "refuses the same outputs when self.ttl declares no payer" $
        keyedStage $ \stage -> do
            payerStage stage ""
            writeBundle (stageDir stage) (paying' [fixedKey])
            bothRefuse stage [] [] [neitherPayer]
    it "reads both of two own keys, whichever of them signs" $
        keyedStage $ \stage -> do
            let two = testKey 7
            payerStage stage $
                declaring
                    [ ("signer.payer", fixedHash)
                    , ("signer.payer", hexOf (keyHashBytes two))
                    ]
            let transactions = paying' [fixedKey, two]
            writeVaultOf (stageDir stage </> "two.age") two
            appendSigners stage transactions [two]
            bothAccept stage
            signAt stage [] (signArgs "two.age" []) >>= signedAll stage
    it "refuses outputs at a second key that self.ttl does not declare" $
        keyedStage $ \stage -> do
            payerStage stage (declaring [("signer.payer", fixedHash)])
            writeBundle (stageDir stage) (paying' [fixedKey, testKey 7])
            bothRefuse stage [] [] [neitherPayer]

-- * Nothing of the bundle before the layer

beforeTheBundle :: Spec
beforeTheBundle = describe "the layer is judged before the bundle is read" $ do
    let unread stage pieces = do
            removeFile (stageDir stage </> "bundle.json")
            result <- sign stage [] []
            refusedEarly stage pieces result
            checked <- checkAt stage [] []
            refusedByCheck' pieces checked
            forM_ [passRun result, checked] $ \refused ->
                runErr refused
                    `shouldSatisfy` (not . isInfixOf "bundle.json")
    it "refuses a changed layer with no bundle to read" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            _ <- commitByHand stage (stageLayer stage)
            appendFile (stageLayer stage </> "self.ttl") "# c\n"
            unread stage ["changed self.ttl"]
    it "refuses an unpinned package with no bundle to read" $
        withSelection 2 $ \stage _ ->
            unread stage ["rules-a", "rules-b"]

identitySettingKept :: Spec
identitySettingKept = describe "identity-setting-kept" $ do
    it "must hold beside the pin the layer applies" $
        withSelection 1 $ \stage packages -> do
            let matching = ["--rules-identity", pinIdentity (pinA packages)]
                other = ["--rules-identity", pinIdentity (unpinned packages)]
            runCell
                stage
                Flag
                (Just "rules-a")
                matching
                (Applied (pinIdentity (pinA packages)) True)
            runCell
                stage
                Flag
                (Just "rules-a")
                other
                (Refused [pinIdentity (unpinned packages)])
    it "never makes an unpinned package acceptable" $
        withSelection 1 $ \stage packages ->
            runCell
                stage
                Flag
                (Just "rules-u")
                ["--rules-identity", pinIdentity (unpinned packages)]
                (Refused [pinIdentity (unpinned packages)])

-- * Own keys

ownKeys :: Spec
ownKeys = describe "own-keys-joined" $ do
    it "names the signer in the view when a package applies, else not" $
        keyedStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer
                (stageLayer stage)
                [pin]
                (declaring [("myself", fixedHash)])
            _ <- commitByHand stage (stageLayer stage)
            result <- sign stage [] []
            runErr (passRun result) `shouldSatisfy` isInfixOf "myself"
            signedAll stage result
    it "does not use self.ttl when no package applies" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] (declaring [("myself", fixedHash)])
            _ <- commitByHand stage (stageLayer stage)
            result <- sign stage [] []
            runErr (passRun result) `shouldSatisfy` (not . isInfixOf "myself")
            signedAll stage result
    it "refuses, after the vault, a key that self.ttl does not declare" $
        keyedStage $ \stage -> do
            let other = hexOf (keyHashBytes (testKey 9))
            writeLayer (stageLayer stage) [] (declaring [("other", other)])
            _ <- commitByHand stage (stageLayer stage)
            result <- sign stage [] []
            (runExit (passRun result), runOut (passRun result))
                `shouldBe` (ExitFailure 25, "")
            runErr (passRun result) `shouldSatisfy` isInfixOf fixedHash
            consumed result
            witnessesOf stage `shouldReturn` []
    it "signs with either of two own keys, and no third" $
        keyedStage $ \stage -> do
            let two = testKey 7
                three = testKey 8
                declared =
                    declaring
                        [ ("one", fixedHash)
                        , ("two", hexOf (keyHashBytes two))
                        ]
            writeLayer (stageLayer stage) [] declared
            _ <- commitByHand stage (stageLayer stage)
            writeVaultOf (stageDir stage </> "two.age") two
            writeVaultOf (stageDir stage </> "three.age") three
            signed1 <- sign stage [] []
            signedAll stage signed1
            -- the bundle must list the second and third keys as signers
            appendSigners stage allKeep [two, three]
            signed2 <- signAt stage [] (signArgs "two.age" [])
            signedAll stage signed2
            third <- signAt stage [] (signArgs "three.age" [])
            runExit (passRun third) `shouldBe` ExitFailure 25
            consumed third
            witnessesOf stage `shouldReturn` []

-- | The stage's bundle again, listing these keys' addresses too.
appendSigners
    :: Stage -> [ConwayTx] -> [SignKeyDSIGN Ed25519DSIGN] -> IO ()
appendSigners stage transactions keys = do
    let base = bundleOf transactions
        added = map (addressText . addressOf) keys
        bundle =
            base
                { bundleSigners =
                    NE.fromList (NE.toList (bundleSigners base) <> added)
                }
    BS.writeFile (stageDir stage </> "bundle.json") (encodeBundle bundle)

localOverlayKept :: Spec
localOverlayKept = describe "local-overlay-kept" $ do
    it "works with a package that comes from a pin" $
        withSelection 1 $ \stage _ -> do
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("me", fixedHash)])
            let extra = ["--local-overlay", "local.ttl"]
            result <- sign stage [] extra
            runErr (passRun result)
                `shouldSatisfy` isInfixOf "local overlay: local.ttl sha256:"
            runErr (passRun result) `shouldSatisfy` isInfixOf "me [local]"
            signedAll stage result
    it
        "refuses before the passphrase a key that self.ttl does not declare"
        $ keyedStage
        $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer
                (stageLayer stage)
                [pin]
                (declaring [("myself", fixedHash)])
            _ <- commitByHand stage (stageLayer stage)
            let other = hexOf (keyHashBytes (testKey 9))
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("them", other)])
            bothRefuse stage [] ["--local-overlay", "local.ttl"] [other]
    it "shows the labels of a key both files declare once each" $
        keyedStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            writeLayer
                (stageLayer stage)
                [pin]
                (declaring [("from-self", fixedHash), ("both", fixedHash)])
            _ <- commitByHand stage (stageLayer stage)
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("from-file", fixedHash), ("both", fixedHash)])
            result <- sign stage [] ["--local-overlay", "local.ttl"]
            let outputs =
                    [ printed
                    | printed <- lines (runErr (passRun result))
                    , "  output 0: " `isPrefixOf` printed
                    ]
                onceEach =
                    "(both [mine], from-file [mine], from-self [mine]) "
            length outputs `shouldBe` length allKeep
            forM_ outputs (`shouldSatisfy` isInfixOf onceEach)
            signedAll stage result
    it "with a layer and no package, is refused for want of one" $
        keyedStage $ \stage -> do
            writeLayer (stageLayer stage) [] ""
            _ <- commitByHand stage (stageLayer stage)
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("me", fixedHash)])
            bothRefuse
                stage
                []
                ["--local-overlay", "local.ttl"]
                ["no rule set package"]
    it "with no layer and no package, is refused as before" $
        keyedStage $ \stage -> do
            writeFile
                (stageDir stage </> "local.ttl")
                (declaring [("me", fixedHash)])
            checked <- checkAt stage [] ["--local-overlay", "local.ttl"]
            runExit checked `shouldBe` ExitFailure 1
            runErr checked `shouldSatisfy` isInfixOf "local-overlay is set"

notReading :: Spec
notReading = describe "key-check-kept and what does not read the layer" $ do
    it "key-check-kept: refuses a key that is not a signer of the bundle" $
        keyedStage $ \stage -> do
            let other = testKey 9
            writeLayer
                (stageLayer stage)
                []
                (declaring [("o", hexOf (keyHashBytes other))])
            _ <- commitByHand stage (stageLayer stage)
            writeVaultOf (stageDir stage </> "other.age") other
            result <- signAt stage [] (signArgs "other.age" [])
            runExit (passRun result) `shouldBe` ExitFailure 25
            consumed result
            witnessesOf stage `shouldReturn` []
    it "sign-tx does not read the layer" $
        withContextStage $ \stage -> do
            writeLayer (stageLayer stage) [] "not turtle\n"
            appendConfig stage ("context-identity: sha256:" <> replicate 64 '0')
            unsigned <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
            key <- makeAbsolute "test/fixtures/vault/golden/payment.skey"
            signedRun <- cwtIn stage [] ["sign-tx", "--signing-key", key] unsigned
            runExit signedRun `shouldBe` ExitSuccess
            length (errLines signedRun) `shouldBe` 1

-- * The story, on the treasury bundle

treasuryStory :: Spec
treasuryStory = describe "the story: init, pin, commit, sign"
    $ it
        "applies the pinned package without naming it, and witnesses verify"
    $ withContextStage
    $ \stage -> do
        pin <-
            treasuryPackageCopy (stageDir stage </> "rules-internal-movement")
        let key = testKey 11
            ok args = do
                r <- contextAt stage args
                (runExit r, runErr r) `shouldBe` (ExitSuccess, "")
        _ <- bundleWithSigner (stageDir stage) [mainnetAddressOf key]
        writeVaultOf (stageDir stage </> "mine.age") key
        ok ["init"]
        ok ["pin", "rules-internal-movement", "--identity", pinIdentity pin]
        ok ["vault", "mine.age", mainnetAddressOf key]
        ok ["commit"]
        identity <- identityOf' (stageLayer stage)
        result <- signAt stage [] (signArgs "mine.age" [])
        let Run code out err = passRun result
        (code, err) `shouldSatisfy` ((== ExitSuccess) . fst)
        lines err `shouldSatisfy` elem (contextOf stage identity)
        err
            `shouldSatisfy` isInfixOf "rule set: amaru-treasury-internal-movement"
        written <- witnessesOf stage
        bundle <- BS.readFile (stageDir stage </> "bundle.json")
        txs <- bundleTransactions' bundle
        length written `shouldBe` length txs
        length (lines out) `shouldBe` length txs
        verified <- forM written $ \name -> do
            parsed <- readWitnessFile (stageDir stage </> name)
            witness <- either fail pure parsed
            pure (any (\t -> witnessVerifies (btxTx t) witness) txs)
        verified `shouldBe` map (const True) written
        appendFile (stageLayer stage </> "self.ttl") "# edited\n"
        refused <- signAt stage [] (signArgs "mine.age" [])
        refusedEarly' refused

-- | A changed layer refuses before the passphrase, naming the file.
refusedEarly' :: PassRun -> Expectation
refusedEarly' result = do
    runExit (passRun result) `shouldBe` ExitFailure 25
    runErr (passRun result) `shouldSatisfy` isInfixOf "changed self.ttl"
    untouched result

-- * Names on the view

{- | A name @self.ttl@ gives is on every row where the view names an
address or a key, marked @[mine]@: the views of the treasury bundle under
the layer are the recorded ones, but for the lines that say how the
package and the own keys came.
-}
namesFromTheLayer :: Spec
namesFromTheLayer = describe "a name self.ttl gives on the view" $ do
    forM_
        [ ("by default", const [])
        , ("by name", const ["--rules", "amaru-treasury-internal-movement"])
        ,
            ( "by directory"
            , \stage ->
                ["--rules", stageDir stage </> "rules-internal-movement"]
            )
        ]
        $ \(how, rules) ->
            it ("is marked [mine] on every row, with the pin applied " <> how) $ do
                own <- readFile (signerView' "treasury-own.ttl")
                treasuryLayer own $ \stage identity -> do
                    golden <- recorded "treasury-own-view.golden.txt"
                    viewOf stage (rules stage)
                        `shouldReturn` underLayer
                            stage
                            identity
                            (filter (not . isPrefixOf "local overlay: ") golden)
    it "leaves every row as the package names it when it declares no key" $
        treasuryLayer "" $ \stage identity -> do
            golden <- recorded "treasury-view.golden.txt"
            viewOf stage [] `shouldReturn` underLayer stage identity golden
    it "joins the names of a --local-overlay file on the same rows" $
        treasuryLayer (declaring [("from-self", treasuryPayer)]) $
            \stage identity -> do
                let file = signerView' "treasury-own.ttl"
                createDirectoryIfMissing
                    True
                    (stageDir stage </> takeDirectory file)
                readFile file >>= writeFile (stageDir stage </> file)
                golden <- recorded "treasury-own-view.golden.txt"
                view <- viewOf stage ["--local-overlay", file]
                let read' = filter ('\t' `notElem`)
                    both =
                        replaced
                            "signer.payer [mine]"
                            "from-self [mine], signer.payer [mine]"
                read' view
                    `shouldBe` map
                        both
                        (underLayer stage identity (read' golden))
    it "is not on the view when no package applies" $
        treasuryStage $ \stage -> do
            without <- viewOf stage []
            own <- readFile (signerView' "treasury-own.ttl")
            writeLayer (stageLayer stage) [] own
            identity <- commitByHand stage (stageLayer stage)
            with <- viewOf stage []
            with `shouldBe` underLayer stage identity without
            with `shouldSatisfy` (not . any (isInfixOf "[mine]"))
            let listed = filter ("  " `isPrefixOf`) (take 8 with)
            listed `shouldSatisfy` ((== 3) . length)
            listed `shouldSatisfy` all (" (unnamed)" `isSuffixOf`)
            with `shouldSatisfy` elem noNames
    it "keeps the names line of a view with no layer" $
        treasuryStage $ \stage -> do
            _ <- treasuryPackageCopy (stageDir stage </> treasuryRules)
            view <- viewOf stage ["--rules", treasuryRules]
            golden <- recorded "treasury-view.golden.txt"
            filter ("names: " `isPrefixOf`) view
                `shouldBe` filter ("names: " `isPrefixOf`) golden
  where
    signerView' name = "test" </> "fixtures" </> "signer-view" </> name
    treasuryRules = "rules-internal-movement"
    noNames =
        "names: none, no rule set package is applied; every address and key is unnamed"
    recorded name = lines <$> readFile (signerView' name)
    treasuryPayer =
        "f8577fbd58f7eb8c31153d2ee2838dfaaa832573cdd32a4481a0c27b"
    treasuryStage action = withContextStage $ \stage -> do
        BS.readFile treasuryBundleFile
            >>= BS.writeFile (stageDir stage </> "bundle.json")
        writeVaultOf (stageDir stage </> vault) fixedKey
        action stage
    treasuryLayer own action = treasuryStage $ \stage -> do
        pin <-
            treasuryPackageCopy (stageDir stage </> "rules-internal-movement")
        writeLayer (stageLayer stage) [pin] own
        identity <- commitByHand stage (stageLayer stage)
        action stage identity
    -- the view, up to the refusal on a passphrase that is not there
    viewOf stage extra = do
        result <-
            cwtAt
                stage
                []
                ( [ "sign"
                  , "bundle.json"
                  , "--signing-key-vault"
                  , vault
                  , "--passphrase-fd"
                  , "900"
                  ]
                    <> extra
                )
        runExit result `shouldBe` ExitFailure 25
        lines <$> asBefore (runErr result)
    underLayer stage identity = map $ \line' ->
        if line' == "context: none in use"
            then contextOf stage identity
            else
                if "rule set: " `isPrefixOf` line'
                    then
                        replaced
                            ", identity not pinned"
                            ", identity matched"
                            line'
                    else
                        replaced
                            "from your local overlay"
                            "from your context layer or local overlay"
                            line'
    replaced from to =
        T.unpack . T.replace from to . T.pack
