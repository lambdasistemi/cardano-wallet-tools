{- |
Module      : Cardano.Wallet.Tools.Wallet.ContextCommandsSpec
Description : The five context commands and what they write
License     : Apache-2.0

The program is run as a process on a home of its own. Identities and
listings come from the files of the directories, computed by the test;
the own keys file is compared with what @cwt local-overlay@ prints.
-}
module Cardano.Wallet.Tools.Wallet.ContextCommandsSpec (spec) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr (..)
    , serialiseAccountAddress
    , serialiseAddr
    )
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Tx.RuleSet (parsePackageIdentity)
import Cardano.Wallet.Tools.Wallet.Command.Context
    ( ContextCommand (..)
    , WriteStep (..)
    , runContextCommandWith
    )
import Cardano.Wallet.Tools.Wallet.Context (ContextSettings (..))
import Codec.Binary.Bech32 qualified as Bech32
import Control.Exception (finally)
import Control.Monad (forM_, when)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import Support.Context
import Support.Ledger
import Support.LocalOverlay (Entity (..), entitiesOf)
import Support.Offline (skeyEnvelope)
import Support.RuleRuns (allKeep, writeBundle)
import Support.Wallet (Run (..))
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , doesPathExist
    , listDirectory
    , removeDirectoryRecursive
    , removeFile
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files
    ( createLink
    , createSymbolicLink
    , fileMode
    , getFileStatus
    , getSymbolicLinkStatus
    , isSymbolicLink
    , setFileMode
    )
import Test.Hspec

spec :: Spec
spec = describe
    "Cardano.Wallet.Tools.Wallet.Command.Context: the context commands"
    $ do
        contextInit
        whichDirectory
        contextPin
        contextVault
        contextStatus
        contextCommit
        configurationKept
        atomicWrites
        baselinesApart
        failedWrites

-- * A layer and the baselines apart

-- | The directory of the baselines of the default configuration file.
baselines :: Stage -> FilePath
baselines stage = stageConfigDir stage </> "context-baseline"

-- | Every way a layer can be, hold or lie in the baseline directory.
overlapping :: [(String, Stage -> IO FilePath)]
overlapping =
    [
        ( "is the baseline directory"
        , pure . baselines
        )
    ,
        ( "lies in the baseline directory"
        , \stage -> pure (baselines stage </> "layer")
        )
    ,
        ( "lies in it through a link"
        , \stage -> do
            createDirectoryIfMissing True (baselines stage </> "real")
            createSymbolicLink
                (baselines stage </> "real")
                (stageDir stage </> "link")
            pure (stageDir stage </> "link")
        )
    ,
        ( "holds it through a link"
        , \stage -> do
            let layer = stageDir stage </> "holder"
            createDirectoryIfMissing True (stageConfigDir stage)
            createSymbolicLink (layer </> "kept") (baselines stage)
            pure layer
        )
    ]

baselinesApart :: Spec
baselinesApart = describe "baseline: apart from the layer" $ do
    forM_ overlapping $ \(what, place) -> do
        it ("init refuses a layer that " <> what) $
            withContextStage $ \stage -> do
                layer <- place stage
                existed <- doesDirectoryExist layer
                run <- contextAt stage ["init", "--context", layer]
                if existed
                    then runExit run `shouldBe` ExitFailure 29
                    else do
                        contextRefusal run [layer, "context-baseline"]
                        doesPathExist layer `shouldReturn` False
        it ("commit refuses a layer that " <> what) $
            withContextStage $ \stage -> do
                layer <- place stage
                writeLayer layer [] ""
                run <- contextAt stage ["commit", "--context", layer]
                contextRefusal run [layer, "context-baseline"]
                doesFileExist (stageConfig stage) `shouldReturn` False

-- * A write that fails

-- | The settings of the stage, with this committed identity.
settingsOf :: Stage -> Maybe String -> IO ContextSettings
settingsOf stage identity = do
    committed <-
        traverse
            ( either (fail . T.unpack) pure
                . parsePackageIdentity
                . T.pack
            )
            identity
    pure $
        ContextSettings
            Nothing
            (stageLayer stage)
            committed
            (stageConfig stage)

{- | Record a vault, doing the damage at this step and failing there; what
the command said.
-}
vaultFailing
    :: Stage -> WriteStep -> IO () -> IO (Either Text [Text])
vaultFailing stage failing damage = do
    settings <- settingsOf stage Nothing
    let look step =
            when (step == failing) $
                damage >> ioError (userError "disk full")
    runContextCommandWith look "cwt" $
        ContextVault
            settings
            (stageDir stage </> "a.age")
            (addressText (addressOf (testKey 1)))
            Nothing

failedWrites :: Spec
failedWrites = describe "a write that fails" $ do
    forM_
        [ ("while it prepares", VaultPrepared)
        , ("at the second rename", OwnKeysWritten)
        ]
        $ \(what, step) ->
            it
                ( "context vault leaves both files, and nothing beside them, when it fails "
                    <> what
                )
                $ withContextStage
                $ \stage -> do
                    initLayer stage
                    let files =
                            mapM
                                (BS.readFile . (stageLayer stage </>))
                                ["self.ttl", "context.json"]
                    earlier <- files
                    outcome <- vaultFailing stage step (pure ())
                    outcome `shouldSatisfy` isLeft
                    files `shouldReturn` earlier
                    sort <$> listDirectory (stageLayer stage)
                        `shouldReturn` ["context.json", "self.ttl"]
    it "context vault names the file it could not put back" $
        withContextStage $ \stage -> do
            initLayer stage
            let own = stageLayer stage </> "self.ttl"
            outcome <-
                vaultFailing stage OwnKeysWritten $
                    removeFile own >> createDirectory own
            either T.unpack (const "") outcome
                `shouldSatisfy` isInfixOf (own <> " was changed")
    it "commit prints the line when the rename fails after the baseline" $
        withContextStage $ \stage -> do
            boundByPermissions
            initLayer stage
            first' <- contextAt stage ["commit"]
            runExit first' `shouldBe` ExitSuccess
            old <- identityOf' (stageLayer stage)
            oldConfig <- BS.readFile (stageConfig stage)
            writeFile (stageLayer stage </> "note.txt") "n\n"
            new <- identityOf' (stageLayer stage)
            settings <- settingsOf stage (Just old)
            let close = \case
                    BaselineWritten ->
                        setFileMode (stageConfigDir stage) 0o500
                    _ -> pure ()
            outcome <-
                runContextCommandWith close "cwt" (ContextCommit settings)
                    `finally` setFileMode (stageConfigDir stage) 0o700
            either T.unpack (const "") outcome
                `shouldSatisfy` isInfixOf ("context-identity: " <> new)
            BS.readFile (stageConfig stage) `shouldReturn` oldConfig
            doesFileExist (baselinePath stage old) `shouldReturn` True
            doesFileExist (baselinePath stage new) `shouldReturn` False
    forM_
        [ ("the configuration directory", stageConfigDir)
        , ("the baseline directory", baselines)
        ]
        $ \(what, closed) ->
            it ("commit prints the line when " <> what <> " is read-only") $
                withContextStage $ \stage -> do
                    boundByPermissions
                    writeLayer (stageDir stage </> "elsewhere") [] ""
                    createDirectoryIfMissing True (closed stage)
                    setFileMode (closed stage) 0o500
                    run <-
                        contextAt stage ["commit", "--context", "elsewhere"]
                            `finally` setFileMode (closed stage) 0o700
                    identity <- identityOf' (stageDir stage </> "elsewhere")
                    contextRefusal
                        run
                        [stageConfig stage, "context-identity: " <> identity]

-- * Reading what was written

jsonOf :: FilePath -> IO Value
jsonOf path = do
    bytes <- BS.readFile path
    either (fail . (("not JSON: " <> path <> ": ") <>)) pure $
        eitherDecodeStrict bytes

field :: Text -> Value -> Value
field name = \case
    Object o
        | Just v <- KeyMap.lookup (Key.fromText name) o -> v
    other -> error ("no field " <> T.unpack name <> " in " <> show other)

arrayOf :: Value -> [Value]
arrayOf = \case
    Array a -> toList a
    other -> error ("not an array: " <> show other)

stringOf :: Value -> String
stringOf = \case
    String t -> T.unpack t
    other -> error ("not a string: " <> show other)

layerFile :: Stage -> IO Value
layerFile stage = jsonOf (stageLayer stage </> "context.json")

-- | The files of a directory with their bytes, to see nothing changed.
contentsOf :: FilePath -> IO [(FilePath, ByteString)]
contentsOf dir = do
    names <- sort <$> listDirectory dir
    mapM (\n -> (,) n <$> BS.readFile (dir </> n)) names

initLayer :: Stage -> IO ()
initLayer stage = do
    run <- contextAt stage ["init"]
    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")

statusLines :: Stage -> IO [String]
statusLines stage = do
    run <- contextAt stage ["status"]
    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
    pure (outLines run)

-- | @cwt bundle check@ of a bundle of the stage.
check :: Stage -> [String] -> IO Run
check stage extra = do
    writeBundle (stageDir stage) allKeep
    cwtAt stage [] (["bundle", "check", "bundle.json"] <> extra)

contextInit :: Spec
contextInit = describe "context-init" $ do
    it
        "creates an empty format 1 layer and an own keys file that declares no key"
        $ withContextStage
        $ \stage -> do
            run <- contextAt stage ["init"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            runOut run `shouldSatisfy` isInfixOf "cwt context commit"
            runOut run `shouldSatisfy` isInfixOf (stageLayer stage)
            layer <- layerFile stage
            field "format" layer `shouldBe` Number 1
            arrayOf (field "packages" layer) `shouldBe` []
            arrayOf (field "vaults" layer) `shouldBe` []
            own <- BS.readFile (stageLayer stage </> "self.ttl")
            entitiesOf own `shouldReturn` []
            statusLines stage >>= (`shouldSatisfy` elem "state: never committed")
    it "refuses anything already at the path and leaves it as it was" $
        withContextStage $ \stage -> do
            initLayer stage
            appendFile (stageLayer stage </> "self.ttl") "# mine\n"
            kept <- contentsOf (stageLayer stage)
            run <- contextAt stage ["init"]
            contextRefusal run [stageLayer stage]
            contentsOf (stageLayer stage) `shouldReturn` kept
    it "refuses a file and an empty directory at the path" $
        withContextStage $ \stage -> do
            writeFile (stageDir stage </> "occupied") "mine\n"
            file <- contextAt stage ["init", "--context", "occupied"]
            contextRefusal file ["occupied"]
            readFile (stageDir stage </> "occupied") `shouldReturn` "mine\n"
            createDirectoryIfMissing True (stageDir stage </> "empty")
            directory <- contextAt stage ["init", "--context", "empty"]
            contextRefusal directory ["empty"]
            listDirectory (stageDir stage </> "empty") `shouldReturn` []

whichDirectory :: Spec
whichDirectory =
    describe
        "the layer's directory: the flag, the variable, the key, then the default"
        $ it "takes them in that order"
        $ withContextStage
        $ \stage -> do
            createDirectoryIfMissing True (stageConfigDir stage)
            writeFile (stageConfig stage) "context: from-key\n"
            let made name run = do
                    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
                    doesFileExist (stageDir stage </> name </> "context.json")
                        `shouldReturn` True
            made "from-flag"
                =<< cwtAt
                    stage
                    [("CWT_CONTEXT", "from-variable")]
                    ["context", "init", "--context", "from-flag"]
            made "from-variable"
                =<< cwtAt
                    stage
                    [("CWT_CONTEXT", "from-variable")]
                    ["context", "init"]
            made "from-key" =<< contextAt stage ["init"]
            removeFile (stageConfig stage)
            run <- contextAt stage ["init"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            doesFileExist (stageLayer stage </> "context.json")
                `shouldReturn` True

contextPin :: Spec
contextPin = describe "context-pin" $ do
    it "without --identity prints the package and records nothing" $
        withContextStage $ \stage -> do
            initLayer stage
            pin <- namedPackage (stageDir stage) "rules-a"
            kept <- contentsOf (stageLayer stage)
            run <- contextAt stage ["pin", "rules-a"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            forM_ ["rules-a", "1.0.0", pinIdentity pin] $ \piece ->
                runOut run `shouldSatisfy` isInfixOf piece
            runOut run
                `shouldSatisfy` isInfixOf
                    ("cwt context pin rules-a --identity " <> pinIdentity pin)
            contentsOf (stageLayer stage) `shouldReturn` kept
    it "refuses another identity, naming both, and records nothing" $
        withContextStage $ \stage -> do
            initLayer stage
            pin <- namedPackage (stageDir stage) "rules-a"
            kept <- contentsOf (stageLayer stage)
            let other = "sha256:" <> replicate 64 'a'
            run <- contextAt stage ["pin", "rules-a", "--identity", other]
            contextRefusal run [other, pinIdentity pin]
            contentsOf (stageLayer stage) `shouldReturn` kept
    it "records name, identity and the absolute directory" $
        withContextStage $ \stage -> do
            initLayer stage
            pin <- namedPackage (stageDir stage) "rules-a"
            run <-
                contextAt stage ["pin", "rules-a", "--identity", pinIdentity pin]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            layer <- layerFile stage
            map
                (\p -> map (stringOf . (`field` p)) ["name", "identity", "directory"])
                (arrayOf (field "packages" layer))
                `shouldBe` [["rules-a", pinIdentity pin, stageDir stage </> "rules-a"]]
    it
        "replaces a name already pinned and prints the old and the new identity"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            old <- namedPackage (stageDir stage) "rules-a"
            other <- namedPackage (stageDir stage) "rules-b"
            forM_ [old, other] $ \pin -> do
                run <-
                    contextAt
                        stage
                        ["pin", pinDirectory pin, "--identity", pinIdentity pin]
                runExit run `shouldBe` ExitSuccess
            writeFile (stageDir stage </> "rules-a" </> "README") "changed\n"
            new <- identityOf' (stageDir stage </> "rules-a")
            run <- contextAt stage ["pin", "rules-a", "--identity", new]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            forM_ [pinIdentity old, new] $ \piece ->
                runOut run `shouldSatisfy` isInfixOf piece
            layer <- layerFile stage
            map
                (\p -> map (stringOf . (`field` p)) ["name", "identity"])
                (arrayOf (field "packages" layer))
                `shouldBe` [["rules-a", new], ["rules-b", pinIdentity other]]
    it "refuses a directory that the rule set loader refuses" $
        withContextStage $ \stage -> do
            initLayer stage
            createDirectoryIfMissing True (stageDir stage </> "broken")
            run <- contextAt stage ["pin", "broken"]
            contextRefusal run ["broken", "rule-set.json"]
    it "keeps the reserved fields of the layer it rewrites" $
        withContextStage $ \stage -> do
            initLayer stage
            writeFile (stageLayer stage </> "context.json") $
                "{\"format\":1,\"packages\":[],\"vaults\":[],"
                    <> "\"chainBackend\":{\"url\":\"x\",\"n\":[1,2]},"
                    <> "\"locknessAnchors\":\"later\"}\n"
            pin <- namedPackage (stageDir stage) "rules-a"
            run <-
                contextAt stage ["pin", "rules-a", "--identity", pinIdentity pin]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            layer <- layerFile stage
            field "locknessAnchors" layer `shouldBe` String "later"
            field "url" (field "chainBackend" layer) `shouldBe` String "x"
    it "without a layer says to create one" $
        withContextStage $ \stage -> do
            pin <- namedPackage (stageDir stage) "rules-a"
            run <-
                contextAt stage ["pin", "rules-a", "--identity", pinIdentity pin]
            contextRefusal run ["cwt context init"]
            doesPathExist (stageLayer stage) `shouldReturn` False

-- | The text @cwt local-overlay@ prints for a key on a network.
printedOverlay :: Stage -> String -> FilePath -> IO ByteString
printedOverlay stage magic' skey = do
    run <-
        cwtAt
            stage
            []
            ["local-overlay", "--signing-key", skey, "--network-magic", magic']
    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
    pure (BC.pack (runOut run))

stakeText :: Addr -> String
stakeText = \case
    Addr _ _ (StakeRefBase credential) ->
        bech32 "stake_test" $
            serialiseAccountAddress
                (AccountAddress Testnet (AccountId credential))
    _ -> error "no stake reference"

bech32 :: Text -> ByteString -> String
bech32 prefix bytes = T.unpack $ case Bech32.humanReadablePartFromText prefix of
    Right hrp ->
        Bech32.encodeLenient hrp (Bech32.dataPartFromBytes bytes)
    Left e -> error (show e)

baseAddress :: Addr
baseAddress = case (addressOf (testKey 2), addressOf (testKey 3)) of
    (Addr network payment _, Addr _ (KeyHashObj stake) _) ->
        Addr network payment (StakeRefBase (KeyHashObj (coerceKeyRole stake)))
    _ -> error "ContextCommandsSpec: not a key address"

contextVault :: Spec
contextVault = describe "context-vault" $ do
    it
        "writes for the first key exactly what cwt local-overlay prints for it"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            BS.writeFile (stageDir stage </> "a.skey") (skeyEnvelope (testKey 1))
            let address = T.unpack (addressText (addressOf (testKey 1)))
            run <- contextAt stage ["vault", "a.age", address]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            printed <- printedOverlay stage "42" "a.skey"
            BS.readFile (stageLayer stage </> "self.ttl") `shouldReturn` printed
            layer <- layerFile stage
            map
                (\v -> map (stringOf . (`field` v)) ["vault", "address"])
                (arrayOf (field "vaults" layer))
                `shouldBe` [[stageDir stage </> "a.age", address]]
    it
        "does nothing for the same record again, and refuses another address"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            let address = T.unpack (addressText (addressOf (testKey 1)))
                other = T.unpack (addressText (addressOf (testKey 2)))
            first <- contextAt stage ["vault", "a.age", address]
            runExit first `shouldBe` ExitSuccess
            kept <- contentsOf (stageLayer stage)
            again <- contextAt stage ["vault", "a.age", address]
            (runExit again, runErr again) `shouldBe` (ExitSuccess, "")
            contentsOf (stageLayer stage) `shouldReturn` kept
            clash <- contextAt stage ["vault", "a.age", other]
            contextRefusal clash [address, other]
            contentsOf (stageLayer stage) `shouldReturn` kept
    it "keeps what the own keys file holds and adds the next key" $
        withContextStage $ \stage -> do
            initLayer stage
            let one = T.unpack (addressText (addressOf (testKey 1)))
                two = bech32 "addr_test" (serialiseAddr baseAddress)
            forM_ [["vault", "a.age", one], ["vault", "b.age", two]] $ \args -> do
                run <- contextAt stage args
                (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            own <- BS.readFile (stageLayer stage </> "self.ttl")
            declared <- entitiesOf own
            let identifiers =
                    [ (T.unpack (entityLabel e), T.unpack hex)
                    | e <- declared
                    , (_, hex) <- entityIdentifiers e
                    ]
                hexOfKey = hexOf . keyHashBytes
            sort identifiers
                `shouldBe` sort
                    [ ("signer.payer", hexOfKey (testKey 1))
                    , (one, hexOfKey (testKey 1))
                    , ("signer.payer", hexOfKey (testKey 2))
                    , (two, hexOfKey (testKey 2))
                    ]
            status <- statusLines stage
            forM_ [one, two] $ \address ->
                status `shouldSatisfy` any (isInfixOf address)
    it "keeps a statement written by hand" $
        withContextStage $ \stage -> do
            initLayer stage
            writeFile (stageLayer stage </> "self.ttl") "# written by hand\n"
            run <-
                contextAt
                    stage
                    ["vault", "a.age", T.unpack (addressText (addressOf (testKey 1)))]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            own <- readFile (stageLayer stage </> "self.ttl")
            own `shouldSatisfy` isInfixOf "# written by hand\n"
    it
        "records a vault identity label and keeps two labels of one vault apart"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            let one = T.unpack (addressText (addressOf (testKey 1)))
                two = T.unpack (addressText (addressOf (testKey 2)))
            forM_
                [ ["vault", "a.age", one, "--vault-identity", "hot"]
                , ["vault", "a.age", two, "--vault-identity", "cold"]
                ]
                $ \args -> do
                    run <- contextAt stage args
                    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            layer <- layerFile stage
            map
                (stringOf . field "vaultIdentity")
                (arrayOf (field "vaults" layer))
                `shouldBe` ["hot", "cold"]
    it
        "refuses an address that does not pay to a key, and records nothing"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            kept <- contentsOf (stageLayer stage)
            let script =
                    bech32 "addr_test" . serialiseAddr $
                        Addr
                            Testnet
                            ( ScriptHashObj
                                (ScriptHash (fromJust (hashFromBytes (BS.replicate 28 7))))
                            )
                            StakeRefNull
                byron =
                    "Ae2tdPvUPEZFRbyhz3cpfC2CumGzNkFBN2L42rcUc2yjQpEkxDbkPodpMAi"
            forM_ [script, stakeText baseAddress, byron, "not-an-address"] $
                \address -> do
                    run <- contextAt stage ["vault", "a.age", address]
                    contextRefusal run [address]
                    contentsOf (stageLayer stage) `shouldReturn` kept

contextStatus :: Spec
contextStatus = describe "context-status" $ do
    it "with no layer says so and names context init, with status 0" $
        withContextStage $ \stage -> do
            status <- statusLines stage
            unlines status `shouldSatisfy` isInfixOf "no context layer"
            unlines status `shouldSatisfy` isInfixOf "cwt context init"
    it "names the added, changed and removed files since the commit" $
        withContextStage $ \stage -> do
            initLayer stage
            writeFile (stageLayer stage </> "old.txt") "old\n"
            committed <- contextAt stage ["commit"]
            runExit committed `shouldBe` ExitSuccess
            identity <- identityOf' (stageLayer stage)
            unchanged <- statusLines stage
            unchanged `shouldSatisfy` elem ("state: committed " <> identity)
            removeFile (stageLayer stage </> "old.txt")
            writeFile (stageLayer stage </> "new.txt") "new\n"
            appendFile (stageLayer stage </> "self.ttl") "# more\n"
            changed <- statusLines stage
            forM_
                [ "state: changed since " <> identity <> " was committed"
                , "  added: new.txt"
                , "  changed: self.ttl"
                , "  removed: old.txt"
                ]
                $ \wanted -> changed `shouldSatisfy` elem wanted
    it
        "says each pin is there, changed or not there, and what is not used"
        $ withContextStage
        $ \stage -> do
            a <- namedPackage (stageDir stage) "rules-a"
            b <- namedPackage (stageDir stage) "rules-b"
            c <- namedPackage (stageDir stage) "rules-c"
            writeLayer (stageLayer stage) [a, b, c] ""
            appendFile (pinDirectory b </> "rule-set.json") "\n"
            found <- identityOf' (pinDirectory b)
            removeDirectoryRecursive (pinDirectory c)
            createDirectoryIfMissing True (stageLayer stage </> "empty")
            createDirectoryIfMissing True (stageLayer stage </> "sub")
            writeFile (stageLayer stage </> "sub" </> "deep.txt") "d\n"
            writeFile (stageLayer stage </> "notes.txt") "n\n"
            status <- statusLines stage
            let about pin pieces =
                    status
                        `shouldSatisfy` any
                            ( \l ->
                                all
                                    (`isInfixOf` l)
                                    (pinName pin : pinDirectory pin : pieces)
                            )
            about a [pinIdentity a, ": there"]
            about b [found]
            about c ["not there"]
            forM_
                [ "not used: notes.txt"
                , "not used: sub/deep.txt"
                , "not used: empty/"
                ]
                $ \wanted -> status `shouldSatisfy` elem wanted
    it "names the reserved fields, by name only, and each vault record" $
        withContextStage $ \stage -> do
            let address = T.unpack (addressText (addressOf (testKey 1)))
            writeLayer (stageLayer stage) [] ""
            writeFile (stageLayer stage </> "context.json") $
                "{\"format\":1,\"packages\":[],\"vaults\":[{\"vault\":\"/v/a.age\",\"vaultIdentity\":\"hot\",\"address\":\""
                    <> address
                    <> "\"}],\"chainBackend\":\"secret-value\",\"locknessAnchors\":7}\n"
            status <- statusLines stage
            unlines status `shouldSatisfy` isInfixOf "chainBackend"
            unlines status `shouldSatisfy` isInfixOf "locknessAnchors"
            unlines status `shouldSatisfy` (not . isInfixOf "secret-value")
            status
                `shouldSatisfy` any
                    ( \l ->
                        all (`isInfixOf` l) ["/v/a.age", "hot", address]
                    )

contextCommit :: Spec
contextCommit = describe "context-commit" $ do
    it
        "writes the baseline, the listing of the identity, then context-identity"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            run <- contextAt stage ["commit"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            identity <- identityOf' (stageLayer stage)
            forM_ ["added: context.json", "added: self.ttl", identity] $
                \piece -> runOut run `shouldSatisfy` isInfixOf piece
            listing <- listingOf (stageLayer stage)
            BS.readFile (baselinePath stage identity) `shouldReturn` listing
            readConfig stage
                `shouldReturn` Just (BC.pack ("context-identity: " <> identity <> "\n"))
    it "writes nothing when nothing changed" $
        withContextStage $ \stage -> do
            initLayer stage
            first <- contextAt stage ["commit"]
            runExit first `shouldBe` ExitSuccess
            identity <- identityOf' (stageLayer stage)
            setFileMode (stageConfig stage) 0o444
            removeFile (baselinePath stage identity)
            again <- contextAt stage ["commit"]
            (runExit again, runErr again) `shouldBe` (ExitSuccess, "")
            runOut again `shouldSatisfy` isInfixOf "nothing written"
            doesFileExist (baselinePath stage identity) `shouldReturn` False
    it "removes the old baseline once the new identity is in place" $
        withContextStage $ \stage -> do
            initLayer stage
            first <- contextAt stage ["commit"]
            runExit first `shouldBe` ExitSuccess
            old <- identityOf' (stageLayer stage)
            appendFile (stageLayer stage </> "self.ttl") "# more\n"
            second <- contextAt stage ["commit"]
            (runExit second, runErr second) `shouldBe` (ExitSuccess, "")
            runOut second `shouldSatisfy` isInfixOf "changed: self.ttl"
            new <- identityOf' (stageLayer stage)
            listDirectory (stageConfigDir stage </> "context-baseline")
                `shouldReturn` [drop 7 new]
            old `shouldNotBe` new
    it
        "refuses a layer that sign would refuse to read, and writes nothing"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            writeFile (stageLayer stage </> "context.json") "{\"format\":2}\n"
            run <- contextAt stage ["commit"]
            contextRefusal run ["format"]
            readConfig stage `shouldReturn` Nothing
            doesDirectoryExist (stageConfigDir stage </> "context-baseline")
                `shouldReturn` False

-- | A configuration before the commit and what it must be after it.
data ConfigCase = ConfigCase
    { caseName :: String
    , configBefore :: FilePath -> ByteString
    -- ^ the file, given the directory of a rule set package
    , configAfter :: FilePath -> String -> ByteString
    -- ^ the file after, given that directory and the identity
    }

zeros :: ByteString
zeros = "sha256:" <> BC.replicate 64 '0'

added :: String -> ByteString
added identity = "context-identity: " <> BC.pack identity

configCases :: [ConfigCase]
configCases =
    [ ConfigCase
        "comments are kept and the line is added at the end"
        (\d -> "# my profile\n" <> rulesKey d <> "  # mine\n\n# end\n")
        ( \d x ->
            "# my profile\n"
                <> rulesKey d
                <> "  # mine\n\n# end\n"
                <> added x
                <> "\n"
        )
    , ConfigCase
        "a file with no final newline"
        rulesKey
        (\d x -> rulesKey d <> "\n" <> added x <> "\n")
    , ConfigCase
        "an existing context-identity keeps its place and its comment"
        ( \d ->
            "context-identity: " <> zeros <> "   # old\n" <> rulesKey d <> "\n"
        )
        (\d x -> added x <> "   # old\n" <> rulesKey d <> "\n")
    , ConfigCase
        "a quoted key and value"
        (\d -> rulesKey d <> "\n\"context-identity\": \"" <> zeros <> "\"\n")
        ( \d x -> rulesKey d <> "\n\"context-identity\": " <> BC.pack x <> "\n"
        )
    , ConfigCase
        "the same words in a comment and in a nested key are left alone"
        ( \d ->
            rulesKey d
                <> "\n# context-identity: sha256:dead\nprofile:\n  context-identity: nope\n"
        )
        ( \d x ->
            rulesKey d
                <> "\n# context-identity: sha256:dead\nprofile:\n  context-identity: nope\n"
                <> added x
                <> "\n"
        )
    , ConfigCase
        "a file with CRLF line ends"
        (\d -> rulesKey d <> "\r\n")
        (\d x -> rulesKey d <> "\r\n" <> added x <> "\r\n")
    , ConfigCase
        "an empty file"
        (const "")
        (\_ x -> added x <> "\n")
    ]
  where
    rulesKey d = "rules: " <> BC.pack d

configurationKept :: Spec
configurationKept = describe "configuration-kept" $ do
    forM_ configCases $ \c ->
        it (caseName c) $
            withContextStage $ \stage -> do
                pin <- namedPackage (stageDir stage) "rules-a"
                initLayer stage
                let kept = configBefore c (pinDirectory pin)
                BS.writeFile (stageConfig stage) kept
                run <- contextAt stage ["commit"]
                (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
                identity <- identityOf' (stageLayer stage)
                readConfig stage
                    `shouldReturn` Just (configAfter c (pinDirectory pin) identity)
                -- the program itself reads the new identity and the other keys
                said <- check stage []
                (runExit said, null (outLines said)) `shouldBe` (ExitSuccess, False)
                errLines said
                    `shouldSatisfy` elem
                        ("context: " <> stageLayer stage <> " " <> identity <> " committed")
                if "rules: " `BS.isInfixOf` kept
                    then runErr said `shouldSatisfy` isInfixOf "rule set: rules-a"
                    else runErr said `shouldSatisfy` isInfixOf "no rules applied"
    it "creates a missing configuration file" $
        withContextStage $ \stage -> do
            writeLayer (stageLayer stage </> "..") [] ""
            removeFile (stageConfigDir stage </> "context.json")
            removeFile (stageConfigDir stage </> "self.ttl")
            removeDirectoryRecursive (stageConfigDir stage)
            writeLayer (stageDir stage </> "elsewhere") [] ""
            run <- contextAt stage ["commit", "--context", "elsewhere"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            identity <- identityOf' (stageDir stage </> "elsewhere")
            readConfig stage
                `shouldReturn` Just (BC.pack ("context-identity: " <> identity <> "\n"))
    it "updates the target of a configuration file that is a link" $
        withContextStage $ \stage -> do
            initLayer stage
            createDirectoryIfMissing True (stageDir stage </> "dotfiles")
            let target = stageDir stage </> "dotfiles" </> "cwt.yaml"
            writeFile target "network-magic: 42\n"
            createSymbolicLink target (stageConfig stage)
            run <- contextAt stage ["commit"]
            (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
            identity <- identityOf' (stageLayer stage)
            status <- getSymbolicLinkStatus (stageConfig stage)
            isSymbolicLink status `shouldBe` True
            BS.readFile target
                `shouldReturn` BC.pack
                    ("network-magic: 42\ncontext-identity: " <> identity <> "\n")
    it "keeps the mode of the file" $
        withContextStage $ \stage -> do
            initLayer stage
            writeFile (stageConfig stage) "network-magic: 42\n"
            setFileMode (stageConfig stage) 0o600
            run <- contextAt stage ["commit"]
            runExit run `shouldBe` ExitSuccess
            mode <- fileMode <$> getFileStatus (stageConfig stage)
            (mode .&. 0o777) `shouldBe` 0o600
    forM_
        [ ("a read-only file", "network-magic: 42\n", 0o400)
        , ("a flow-style file", "{network-magic: 42}\n", 0o600)
        ,
            ( "a flow-style file that already has the key"
            , "{context-identity: " <> BC.unpack zeros <> "}\n"
            , 0o600
            )
        , ("a file ending a document", "network-magic: 42\n...\n", 0o600)
        ]
        $ \(what, text, mode) ->
            it ("refuses " <> what <> " and prints the line to add") $
                withContextStage $ \stage -> do
                    initLayer stage
                    writeFile (stageConfig stage) text
                    setFileMode (stageConfig stage) mode
                    run <- contextAt stage ["commit"]
                    identity <- identityOf' (stageLayer stage)
                    contextRefusal
                        run
                        [stageConfig stage, "context-identity: " <> identity]
                    readFile (stageConfig stage) `shouldReturn` text
                    doesFileExist (baselinePath stage identity)
                        `shouldReturn` False
    it "refuses a configuration file inside the layer" $
        withContextStage $ \stage -> do
            initLayer stage
            let inside = stageLayer stage </> "config.yaml"
            writeFile inside "network-magic: 42\n"
            run <-
                cwtAt stage [] ["--wallet-config", inside, "context", "commit"]
            contextRefusal run [inside]
            readFile inside `shouldReturn` "network-magic: 42\n"

atomicWrites :: Spec
atomicWrites = describe "atomic-writes: a commit stopped part way" $ do
    it
        "leaves the old commit in force before the rename, and the new one after it"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            first <- contextAt stage ["commit"]
            runExit first `shouldBe` ExitSuccess
            oldConfig <- BS.readFile (stageConfig stage)
            old <- identityOf' (stageLayer stage)
            oldBaseline <- BS.readFile (baselinePath stage old)
            own <- BS.readFile (stageLayer stage </> "self.ttl")
            writeFile (stageLayer stage </> "note.txt") "n\n"
            second <- contextAt stage ["commit"]
            runExit second `shouldBe` ExitSuccess
            newConfig <- BS.readFile (stageConfig stage)
            new <- identityOf' (stageLayer stage)
            newBaseline <- BS.readFile (baselinePath stage new)
            -- stopped between the baseline and the rename of the
            -- configuration file: the old commit judges the layer
            BS.writeFile (stageConfig stage) oldConfig
            BS.writeFile (baselinePath stage old) oldBaseline
            BS.writeFile (baselinePath stage new) newBaseline
            early <- check stage []
            runExit early `shouldBe` ExitFailure 22
            runErr early `shouldSatisfy` isInfixOf "added note.txt"
            removeFile (stageLayer stage </> "note.txt")
            BS.writeFile (stageLayer stage </> "self.ttl") own
            back <- check stage []
            runExit back `shouldBe` ExitSuccess
            errLines back
                `shouldSatisfy` elem
                    ("context: " <> stageLayer stage <> " " <> old <> " committed")
            -- stopped between the rename and the removal of the old one
            writeFile (stageLayer stage </> "note.txt") "n\n"
            BS.writeFile (stageConfig stage) newConfig
            late <- check stage []
            runExit late `shouldBe` ExitSuccess
            errLines late
                `shouldSatisfy` elem
                    ("context: " <> stageLayer stage <> " " <> new <> " committed")
    it
        "writes the baseline, renames the configuration, then drops the old one"
        $ withContextStage
        $ \stage -> do
            initLayer stage
            first <- contextAt stage ["commit"]
            runExit first `shouldBe` ExitSuccess
            old <- identityOf' (stageLayer stage)
            oldConfig <- BS.readFile (stageConfig stage)
            -- a second name of the configuration file as it is now: it
            -- keeps these bytes only if the file is replaced, not rewritten
            let earlier = stageDir stage </> "config.before"
            createLink (stageConfig stage) earlier
            let kept = stageDir stage </> "old-layer"
            copyTree (stageLayer stage) kept
            writeFile (stageLayer stage </> "note.txt") "n\n"
            new <- identityOf' (stageLayer stage)
            committed <-
                either (fail . T.unpack) pure $
                    parsePackageIdentity (T.pack old)
            seen <- newIORef []
            judged <- newIORef []
            let look step = do
                    config <- BS.readFile (stageConfig stage)
                    oldThere <- doesFileExist (baselinePath stage old)
                    newThere <- doesFileExist (baselinePath stage new)
                    modifyIORef'
                        seen
                        ((step, config == oldConfig, oldThere, newThere) :)
                    -- the program judges the disk as it is here: the old
                    -- layer before the rename, the new one after it
                    said <-
                        check stage $ case step of
                            BaselineWritten -> ["--context", kept]
                            _ -> []
                    modifyIORef'
                        judged
                        ( ( runExit said
                          , filter (isPrefixOf "context: ") (errLines said)
                          )
                            :
                        )
            outcome <-
                runContextCommandWith look "cwt" . ContextCommit $
                    ContextSettings
                        Nothing
                        (stageLayer stage)
                        (Just committed)
                        (stageConfig stage)
            outcome `shouldSatisfy` isRight
            reverse
                <$> readIORef seen
                `shouldReturn` [ (BaselineWritten, True, True, True)
                               , (ConfigurationReplaced, False, True, True)
                               ]
            let inForce directory identity =
                    ( ExitSuccess
                    , ["context: " <> directory <> " " <> identity <> " committed"]
                    )
            reverse
                <$> readIORef judged
                `shouldReturn` [ inForce kept old
                               , inForce (stageLayer stage) new
                               ]
            doesFileExist (baselinePath stage old) `shouldReturn` False
            BS.readFile earlier `shouldReturn` oldConfig
    it "leaves no file of its own beside what it writes" $
        withContextStage $ \stage -> do
            initLayer stage
            pin <- namedPackage (stageDir stage) "rules-a"
            forM_
                [ ["pin", "rules-a", "--identity", pinIdentity pin]
                , ["vault", "a.age", T.unpack (addressText (addressOf (testKey 1)))]
                , ["commit"]
                ]
                $ \args -> do
                    run <- contextAt stage args
                    runExit run `shouldBe` ExitSuccess
            inLayer <- listDirectory (stageLayer stage)
            sort inLayer `shouldBe` ["context.json", "self.ttl"]
            beside <- listDirectory (stageConfigDir stage)
            sort beside
                `shouldBe` ["config.yaml", "context", "context-baseline"]
            identity <- identityOf' (stageLayer stage)
            listDirectory (stageConfigDir stage </> "context-baseline")
                `shouldReturn` [drop 7 identity]
