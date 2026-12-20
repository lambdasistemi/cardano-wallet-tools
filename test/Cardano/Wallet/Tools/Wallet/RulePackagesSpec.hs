{- |
Module      : Cardano.Wallet.Tools.Wallet.RulePackagesSpec
Description : cwt reads rule set packages through the shared loader and pins their identity
License     : Apache-2.0

The programs are run as processes on a bundle, a vault and a rule set
package written for the run. What the loader of @cardano-ledger-rdf@
says of the same directory is obtained from the loader at run time, and
what the program prints is compared with it: a program that read a
package any other way would not print what the loader renders.
-}
module Cardano.Wallet.Tools.Wallet.RulePackagesSpec (spec) where

import Cardano.Tx.RuleSet
    ( ExampleOutcome (..)
    , Expectation (..)
    , Observation (..)
    , PackageRefusal (..)
    , RefusalReason (..)
    , checkPackageExamples
    , examplesHold
    , loadRuleSetPackage
    , parsePackageIdentity
    , renderPackageRefusal
    )
import Control.Arrow ((&&&))
import Control.Monad (filterM, forM_)
import Data.Aeson (Value (..), decode, encode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isControl)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort, tails)
import Data.Text qualified as T
import Support.Ledger (hexOf, identityOf)
import Support.Resolution (writeProbe)
import Support.RuleRuns
import Support.Rules
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , listDirectory
    , removeFile
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files
    ( createNamedPipe
    , createSymbolicLink
    , setFileMode
    )
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.RulePackages: cwt reads rule set packages through the loader and pins them"
        $ do
            fixturesArePackages
            valueRulePackageLoads
            targetClassAndOrLoads
            identitySetting
            identityPin
            identityShown
            checkNamesPackage
            refusalsReachUser
            oldFileRefused
            examplesNotRun
            documented

-- * The fixtures

-- | Every directory of the fixtures that is a rule set package.
fixturePackages :: IO [FilePath]
fixturePackages = do
    let parents = [fixtures </> "packages", fixtures </> "devnet"]
    found <-
        concat
            <$> mapM
                (\parent -> map (parent </>) . sort <$> listDirectory parent)
                parents
    filterM doesDirectoryExist found

-- | A copy of a directory tree.
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    forM_ names $ \name -> do
        isDirectory <- doesDirectoryExist (from </> name)
        if isDirectory
            then copyTree (from </> name) (to </> name)
            else copyFile (from </> name) (to </> name)

fixturesArePackages :: Spec
fixturesArePackages = do
    packages <- runIO fixturePackages
    describe
        "fixtures-are-packages: every rule set fixture is a package the loader accepts, whose examples hold"
        $ do
            it "the tree holds the unit fixtures and the devnet ones" $ do
                packages `shouldSatisfy` ((>= 8) . length)
                forM_ ["input-ceiling", "input-ceiling-conforming"] $ \name ->
                    packages
                        `shouldSatisfy` any (isSuffixOf ("devnet" </> name))
            forM_ packages $ \dir ->
                it dir $
                    loadRuleSetPackage Nothing dir >>= \case
                        Left refusal -> expectationFailure (T.unpack (renderPackageRefusal refusal))
                        Right package -> do
                            let outcomes = checkPackageExamples package
                            outcomes `shouldSatisfy` (not . null)
                            outcomes `shouldSatisfy` examplesHold
            it
                "the check can fail: a package whose examples are swapped does not hold"
                $ withTempDir "swapped"
                $ \dir -> do
                    copyTree (fixtures </> "packages" </> "payment-minimum") dir
                    let examples = dir </> "examples"
                    BS.readFile (examples </> "violating.hex")
                        >>= \violating -> do
                            BS.readFile (examples </> "satisfying.hex")
                                >>= BS.writeFile (examples </> "violating.hex")
                            BS.writeFile (examples </> "satisfying.hex") violating
                    package <- loaded dir
                    examplesHold (checkPackageExamples package) `shouldBe` False

-- * A rule that checks value conservation

{- | The package whose rule sums by credential in subqueries, compares
with integer arithmetic and selects distinct rows.
-}
valueConservation :: FilePath
valueConservation = fixtures </> "packages" </> "value-conservation"

valueRulePackageLoads :: Spec
valueRulePackageLoads =
    describe
        "value-rule-package-loads: a rule that sums, groups, nests a subquery, does arithmetic and selects distinct rows loads, and its examples hold"
        $ do
            it "is one of the fixture packages" $ do
                packages <- fixturePackages
                packages `shouldSatisfy` elem valueConservation
            it "loads through the loader, which does not refuse the rule" $
                loadRuleSetPackage Nothing valueConservation >>= \case
                    Left refusal ->
                        expectationFailure (T.unpack (renderPackageRefusal refusal))
                    Right _ -> pure ()
            it "reports the underpaying transaction and passes the paying one" $ do
                package <- loaded valueConservation
                map
                    (outcomeExpected &&& outcomeObserved)
                    (checkPackageExamples package)
                    `shouldBe` [ (ExpectFires, ObservedFires)
                               , (ExpectSilent, ObservedSilent)
                               ]
            it
                "the check can fail: with the examples swapped the rule is not as expected"
                $ withTempDir "swapped-value"
                $ \dir -> do
                    copyTree valueConservation dir
                    let examples = dir </> "examples"
                    BS.readFile (examples </> "violating.hex")
                        >>= \violating -> do
                            BS.readFile (examples </> "satisfying.hex")
                                >>= BS.writeFile (examples </> "violating.hex")
                            BS.writeFile (examples </> "satisfying.hex") violating
                    package <- loaded dir
                    examplesHold (checkPackageExamples package) `shouldBe` False

-- * A shape that targets a class and a rule that uses ||

{- | The package whose shape targets the class of transactions and whose
rule joins the labels of the overlay with @||@ in a filter.
-}
targetClassAndOr :: FilePath
targetClassAndOr = fixtures </> "packages" </> "target-class-and-or"

targetClassAndOrLoads :: Spec
targetClassAndOrLoads =
    describe
        "target-class-or-package-loads: a shape that targets a class and a rule that uses || in FILTER load, and its examples hold"
        $ do
            it "is one of the fixture packages" $ do
                packages <- fixturePackages
                packages `shouldSatisfy` elem targetClassAndOr
            it "loads through the loader, which does not refuse the shape or the rule" $
                loadRuleSetPackage Nothing targetClassAndOr >>= \case
                    Left refusal ->
                        expectationFailure (T.unpack (renderPackageRefusal refusal))
                    Right _ -> pure ()
            it "reports the transaction that pays a stranger and passes the one that pays the application" $ do
                package <- loaded targetClassAndOr
                map
                    (outcomeExpected &&& outcomeObserved)
                    (checkPackageExamples package)
                    `shouldBe` [ (ExpectFires, ObservedFires)
                               , (ExpectSilent, ObservedSilent)
                               ]
            it
                "the check can fail: with the examples swapped the rule is not as expected"
                $ withTempDir "swapped-target-class"
                $ \dir -> do
                    copyTree targetClassAndOr dir
                    let examples = dir </> "examples"
                    BS.readFile (examples </> "violating.hex")
                        >>= \violating -> do
                            BS.readFile (examples </> "satisfying.hex")
                                >>= BS.writeFile (examples </> "violating.hex")
                            BS.writeFile (examples </> "satisfying.hex") violating
                    package <- loaded dir
                    examplesHold (checkPackageExamples package) `shouldBe` False

-- * The identity setting

identitySetting :: Spec
identitySetting =
    describe
        "identity-setting: --rules-identity, CWT_RULES_IDENTITY, rules-identity"
        $ do
            let stage = ["bundle", "check", "no-such-bundle.json"]
                well = "sha256:" <> replicate 64 'a'
            forM_
                [ ("a flag", [], ["--rules-identity", well])
                , ("a variable", [("CWT_RULES_IDENTITY", well)], [])
                ]
                $ \(how, environment, flags) ->
                    it ("refuses an identity with no package, from " <> how) $ do
                        run <- viaCwtEnv environment (stage <> flags)
                        runExit run `shouldBe` ExitFailure 1
                        runOut run `shouldBe` ""
                        runErr run `shouldSatisfy` isInfixOf "rules-identity"
                        runErr run `shouldSatisfy` isInfixOf "no rule set package"
            it "refuses an identity with no package, from the configuration file" $
                withTempDir "identity" $ \dir -> do
                    writeFile (dir </> "config.yaml") ("rules-identity: " <> well <> "\n")
                    run <-
                        viaCwtEnv
                            [("CWT_CONFIG_FILE", dir </> "config.yaml")]
                            stage
                    runExit run `shouldBe` ExitFailure 1
                    runErr run `shouldSatisfy` isInfixOf "rules-identity"
                    runErr run `shouldSatisfy` isInfixOf "no rule set package"
            forM_
                [ ("no prefix", replicate 64 'a')
                , ("another algorithm", "md5:" <> replicate 64 'a')
                , ("capitals", "sha256:" <> replicate 64 'A')
                , ("too short", "sha256:" <> replicate 63 'a')
                , ("too long", "sha256:" <> replicate 65 'a')
                , ("not hex", "sha256:" <> replicate 64 'g')
                ]
                $ \(label, bad) ->
                    forM_
                        [ ("a flag", [], ["--rules-identity", bad])
                        , ("a variable", [("CWT_RULES_IDENTITY", bad)], [])
                        ]
                        $ \(how, environment, flags) ->
                            it ("refuses an identity that is " <> label <> ", from " <> how) $ do
                                run <-
                                    viaCwtEnv
                                        environment
                                        (stage <> ["--rules", "somewhere"] <> flags)
                                runExit run `shouldBe` ExitFailure 1
                                runOut run `shouldBe` ""
                                runErr run `shouldSatisfy` isInfixOf "rules-identity"
                                runErr run `shouldSatisfy` isInfixOf "64 lowercase hex digits"
            it
                "reads the identity the loader prints for a package, from every source"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, identity, _, _] <- packageFacts rules
                    writeFile
                        (dir </> "config.yaml")
                        ("rules-identity: " <> identity <> "\n")
                    runs <-
                        sequence
                            [ viaCwtEnv
                                [("CWT_RULES", rules)]
                                (check dir <> ["--rules-identity", identity])
                            , viaCwtEnv
                                [("CWT_RULES", rules), ("CWT_RULES_IDENTITY", identity)]
                                (check dir)
                            , viaCwtEnv
                                [("CWT_RULES", rules), ("CWT_CONFIG_FILE", dir </> "config.yaml")]
                                (check dir)
                            ]
                    forM_ runs (packagePassOf rules)
  where
    check dir = ["bundle", "check", dir </> "bundle.json"]

-- * The identity pin

-- | The identity with its last digit changed.
otherIdentity :: String -> String
otherIdentity identity =
    init identity <> [if last identity == 'a' then 'b' else 'a']

identityPin :: Spec
identityPin =
    describe
        "identity-pin: a different package is refused before anything is opened"
        $ do
            it "signs and checks with the identity of the package pinned" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, identity, _, _] <- packageFacts rules
                    sign <-
                        signWith
                            [("CWT_RULES", rules), ("CWT_RULES_IDENTITY", identity)]
                            dir
                            (vaultArgs dir)
                            []
                    signed dir 3 sign
                    check <-
                        viaCwtEnv
                            [("CWT_RULES", rules), ("CWT_RULES_IDENTITY", identity)]
                            ["bundle", "check", dir </> "bundle.json"]
                    packagePassOf rules check
            it
                "refuses when the identity pinned is another, naming both, in check and in sign"
                $ withStage lastBreaks
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, found, _, _] <- packageFacts rules
                    let pinned = otherIdentity found
                    sign <-
                        signWith
                            [("CWT_RULES", rules)]
                            dir
                            (vaultArgs dir)
                            ["--rules-identity", pinned]
                    refusedToSign dir sign
                    check <-
                        viaCwtEnv
                            [("CWT_RULES", rules)]
                            ["bundle", "check", dir </> "bundle.json", "--rules-identity", pinned]
                    refusedByCheck check
                    forM_ [sign, check] $ \run -> do
                        length (lines (runErr run)) `shouldBe` 1
                        linesWith [rules, "identity mismatch", pinned, found] run
                            `shouldSatisfy` ((== 1) . length)
                        -- the rules were not judged: no violation line
                        runErr run `shouldSatisfy` (not . isInfixOf "violation")
            it
                "a byte of the package changes its identity: a file the manifest does not name counts"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, identity, _, _] <- packageFacts rules
                    writeFile (rules </> "notes.txt") "published later\n"
                    [_, _, now, _, _] <- packageFacts rules
                    now `shouldNotBe` identity
                    run <-
                        viaCwtEnv
                            [("CWT_RULES", rules)]
                            [ "bundle"
                            , "check"
                            , dir </> "bundle.json"
                            , "--rules-identity"
                            , identity
                            ]
                    refusedByCheck run
                    linesWith ["identity mismatch", identity, now] run
                        `shouldSatisfy` ((== 1) . length)
            forM_
                [
                    ( "the passphrase is not asked for"
                    , \dir ->
                        [ "--signing-key-vault"
                        , dir </> "fixed.age"
                        , "--passphrase-fd"
                        , "900"
                        ]
                    , "cannot read the passphrase from descriptor 900"
                    )
                ,
                    ( "the vault file is not read"
                    , \dir ->
                        [ "--signing-key-vault"
                        , dir </> "no-such.age"
                        , "--passphrase-fd"
                        , "900"
                        ]
                    , "cannot read the vault file"
                    )
                ,
                    ( "the key file is not read"
                    , \dir -> ["--signing-key", dir </> "no-such.skey"]
                    , "cannot read the signing key file"
                    )
                ]
                $ \(label, signer, opening) ->
                    it (label <> ": the identity's refusal, not the signer's") $
                        withStage allKeep $ \dir -> do
                            rules <- writeRuleSet (dir </> "set") paymentRules
                            [_, _, found, _, _] <- packageFacts rules
                            let environment = [("CWT_RULES", rules)]
                            refused <-
                                signWith
                                    environment
                                    dir
                                    (signer dir)
                                    ["--rules-identity", otherIdentity found]
                            refusedToSign dir refused
                            runErr refused `shouldSatisfy` isInfixOf "identity mismatch"
                            runErr refused `shouldSatisfy` (not . isInfixOf opening)
                            -- the control: the same signer is read when the pin holds
                            control <-
                                signWith environment dir (signer dir) ["--rules-identity", found]
                            runErr control `shouldSatisfy` isInfixOf opening
            it "is refused before the bundle is read" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, found, _, _] <- packageFacts rules
                    removeFile (dir </> "bundle.json")
                    sign <-
                        signWith
                            [("CWT_RULES", rules)]
                            dir
                            (vaultArgs dir)
                            ["--rules-identity", otherIdentity found]
                    refusedToSign dir sign
                    runErr sign `shouldSatisfy` isInfixOf "identity mismatch"
                    runErr sign `shouldSatisfy` (not . isInfixOf "bundle.json")

-- * What the programs print of the package

-- | The line with the facts in order, in the run's standard error.
lineOf :: [String] -> Run -> [String]
lineOf facts run =
    [ line | line <- lines (runErr run), "rule set: " `isPrefixOf` line, inOrder facts line
    ]

inOrder :: [String] -> String -> Bool
inOrder [] _ = True
inOrder (needle : more) text =
    case [ drop (length needle) rest | rest <- tails text, needle `isPrefixOf` rest
         ] of
        rest : _ -> inOrder more rest
        [] -> False

identityShown :: Spec
identityShown =
    describe
        "identity-shown: sign's review carries the package it used, pinned or not"
        $ forM_ [("pinned", True), ("not pinned", False)]
        $ \(label, pinned) ->
            it
                ( "one line with the name, the version and the identity, "
                    <> label
                    <> ", before the signer is opened"
                )
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    (name, version, identity) <-
                        packageFacts rules >>= \case
                            (n : v : i : _) -> pure (n, v, i)
                            _ -> fail "the package facts are five strings"
                    run <-
                        signWith
                            [("CWT_RULES", rules)]
                            dir
                            [ "--signing-key-vault"
                            , dir </> "fixed.age"
                            , "--passphrase-fd"
                            , "900"
                            ]
                            (concat [["--rules-identity", identity] | pinned])
                    -- the passphrase cannot be read: the review is all there is
                    refusedToSign dir run
                    runErr run
                        `shouldSatisfy` isInfixOf "cannot read the passphrase from descriptor 900"
                    lineOf [name, version, identity] run `shouldSatisfy` ((== 1) . length)
                    let beforeAsk =
                            takeWhile
                                (not . isInfixOf "cannot read the passphrase")
                                (lines (runErr run))
                    beforeAsk `shouldSatisfy` any (\l -> "rule set: " `isPrefixOf` l)

checkNamesPackage :: Spec
checkNamesPackage =
    describe
        "check-names-package: bundle check names the package it checked against"
        $ do
            it "on a pass, with the vocabulary" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- packageFacts rules
                    run <- checkRules rules dir
                    packagePassOf rules run
                    lineOf facts run `shouldSatisfy` ((== 1) . length)
            it "on a rule refusal too" $
                withStage lastBreaks $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- packageFacts rules
                    run <- checkRules rules dir
                    refusedByCheck run
                    lineOf facts run `shouldSatisfy` ((== 1) . length)
                    linesWith ["violation"] run `shouldSatisfy` (not . null)
            it "on a refusal of the bundle itself, the package having loaded" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- packageFacts rules
                    BS.writeFile (dir </> "bundle.json") "not a bundle"
                    run <- checkRules rules dir
                    refusedByCheck run
                    lineOf facts run `shouldSatisfy` ((== 1) . length)
            it "never when the package did not load" $
                withStage allKeep $ \dir -> do
                    run <- checkRules (dir </> "no-such-package") dir
                    refusedByCheck run
                    runErr run `shouldSatisfy` (not . isInfixOf "rule set: ")
            it
                "names the package a rule change of the same name and version still tells apart"
                $ withStage allKeep
                $ \dir -> do
                    one <- writeRuleSet (dir </> "one") paymentRules
                    two <- writeRuleSet (dir </> "two") paymentRules
                    writeProbe two "extra" "$this cardano:hasFee -1 ."
                    [name1, version1, identity1, _, _] <- packageFacts one
                    [name2, version2, identity2, _, _] <- packageFacts two
                    (name1, version1) `shouldBe` (name2, version2)
                    identity1 `shouldNotBe` identity2
                    a <- checkRules one dir
                    b <- checkRules two dir
                    lineOf [name1, version1, identity1] a
                        `shouldSatisfy` ((== 1) . length)
                    lineOf [name2, version2, identity2] b
                        `shouldSatisfy` ((== 1) . length)
                    lineOf [identity1] b `shouldBe` []

-- * Refusals of the loader

-- | The reason of a refusal, by name; every reason has one.
reasonKey :: RefusalReason -> String
reasonKey = \case
    MalformedManifest{} -> "malformed manifest"
    UnknownFormatVersion{} -> "unknown format version"
    UnsupportedVocabulary{} -> "unsupported vocabulary"
    UnsupportedConstruct{} -> "unsupported construct"
    InvalidContent{} -> "invalid content"
    MissingFile -> "missing file"
    PathEscapesPackage{} -> "path escaping the package"
    SymbolicLink -> "symbolic link"
    SpecialFile -> "special file"
    IdentityMismatch{} -> "identity mismatch"
    UndecodableExample{} -> "undecodable example transaction"
    UnreadableFile{} -> "unreadable file"
    LimitExceeded{} -> "limit exceeded"
    UnrepresentablePath -> "path with a newline"

-- | Change the manifest of a package.
editManifest
    :: FilePath -> (KeyMap.KeyMap Value -> KeyMap.KeyMap Value) -> IO ()
editManifest dir change = do
    bytes <- BS.readFile (manifestFile dir)
    case decode (BSL.fromStrict bytes) of
        Just (Object top) ->
            BS.writeFile
                (manifestFile dir)
                (BSL.toStrict (encode (Object (change top))))
        _ -> expectationFailure "the manifest is not an object"

-- | A package made to be refused for one reason, and what makes it so.
data Refused = Refused
    { refusedKey :: String
    , refusedSpec :: RuleSpec
    , refusedBreak :: FilePath -> IO ()
    }

refusals :: [Refused]
refusals =
    [ Refused "malformed manifest" paymentRules $ \dir ->
        writeFile (manifestFile dir) "{}"
    , Refused "unknown format version" paymentRules $ \dir ->
        editManifest dir (KeyMap.insert "format" (Number 2))
    , Refused "unsupported vocabulary" paymentRules $ \dir ->
        editManifest
            dir
            ( KeyMap.insert
                "vocabulary"
                ( Object
                    ( KeyMap.fromList
                        [ ("iri", String "https://example.test/vocab")
                        , ("version", String "9.9.9")
                        ]
                    )
                )
            )
    , Refused
        "unsupported construct"
        noRules{specShapes = [nestedConstraintRule]}
        (const (pure ()))
    , Refused "invalid content" typedRules' $ \dir ->
        writeFile (dir </> "blueprints" </> "order.cip57.json") "{}"
    , Refused "missing file" paymentRules $ \dir ->
        removeFile (dir </> "rules" </> "payment-minimum.shacl.ttl")
    , Refused "path escaping the package" paymentRules $ \dir ->
        editManifest dir $
            KeyMap.insert
                "rules"
                ( Array
                    ( pure
                        ( Object
                            ( KeyMap.fromList
                                [ ("file", String "../outside.shacl.ttl")
                                , ("examples", Object mempty)
                                ]
                            )
                        )
                    )
                )
    , Refused "symbolic link" paymentRules $ \dir ->
        createSymbolicLink
            (dir </> "rules" </> "payment-minimum.shacl.ttl")
            (dir </> "link.shacl.ttl")
    , Refused "special file" paymentRules $ \dir ->
        createNamedPipe (dir </> "pipe") 0o600
    , Refused "undecodable example transaction" paymentRules $ \dir ->
        writeFile
            (dir </> "examples" </> "payment-minimum" </> "violating.hex")
            "zz"
    , Refused "unreadable file" paymentRules $ \dir ->
        setFileMode (dir </> "rules" </> "payment-minimum.shacl.ttl") 0
    , Refused "limit exceeded" paymentRules $ \dir ->
        BS.writeFile
            (dir </> "large.bin")
            (BS.replicate (16 * 1024 * 1024 + 1) 0)
    , Refused "path with a newline" paymentRules $ \dir ->
        writeFile (dir </> "two\nlines.txt") "x"
    ]
  where
    typedRules' =
        paymentRules
            { specEvidence = ["typed-datums"]
            , specBlueprints = [(orderScriptHash, orderBlueprint)]
            }

refusalsReachUser :: Spec
refusalsReachUser =
    describe
        "refusals-reach-user: every reason of the loader ends check with 22 and sign with 25, in one line"
        $ do
            forM_ refusals $ \refused ->
                it (refusedKey refused) $
                    withStage allKeep $ \dir -> do
                        rules <- writeRuleSet (dir </> "set") (refusedSpec refused)
                        refusedBreak refused rules
                        refusal <-
                            loadRuleSetPackage Nothing rules >>= \case
                                Left found -> pure found
                                Right _ -> expectationFailure "the loader accepts it" >> fail "accepted"
                        -- the break makes the reason it is meant to
                        reasonKey (refusalReason refusal) `shouldBe` refusedKey refused
                        let rendered = T.unpack (renderPackageRefusal refusal)
                        sign <-
                            signWith
                                [("CWT_RULES", rules)]
                                dir
                                [ "--signing-key-vault"
                                , dir </> "fixed.age"
                                , "--passphrase-fd"
                                , "900"
                                ]
                                []
                        refusedToSign dir sign
                        check <- checkRules rules dir
                        refusedByCheck check
                        forM_ [sign, check] $ \run -> do
                            length (lines (runErr run)) `shouldBe` 1
                            linesWith [rules, rendered] run `shouldSatisfy` ((== 1) . length)
                            runErr run `shouldSatisfy` (not . isInfixOf "descriptor 900")
                            runErr run `shouldSatisfy` (not . any isControl . filter (/= '\n'))
            it
                "the identity mismatch is one of them: it is the pin, tested above, with the loader's own words"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    [_, _, found, _, _] <- packageFacts rules
                    let pinned = otherIdentity found
                    refusal <-
                        loadRuleSetPackage
                            (either (const Nothing) Just (parseIdentity pinned))
                            rules
                    case refusal of
                        Left found' -> reasonKey (refusalReason found') `shouldBe` "identity mismatch"
                        Right _ -> expectationFailure "the loader accepts it"
            it "the reasons of the table are all different" $
                sort (map refusedKey refusals)
                    `shouldBe` sort (nubStrings (map refusedKey refusals))
  where
    nubStrings = foldr (\x acc -> x : filter (/= x) acc) []
    parseIdentity = parsePackageIdentity . T.pack

oldFileRefused :: Spec
oldFileRefused =
    describe
        "old-file-refused: a version 1 wallet rule set file is refused by the loader, with its own reason"
        $ do
            let old =
                    "{\"version\": 1, \"shapes\": \"shapes\", \"evidence\": []}\n"
            forM_
                [ ("the file", \dir -> dir </> "old" </> "rules.json")
                , ("its directory", (</> "old"))
                ]
                $ \(label, target) ->
                    it ("naming " <> label) $
                        withStage allKeep $ \dir -> do
                            createDirectoryIfMissing True (dir </> "old" </> "shapes")
                            writeFile (dir </> "old" </> "rules.json") old
                            copyFile
                                (fixtures </> paymentMinimumRule)
                                (dir </> "old" </> "shapes" </> "payment-minimum.shacl.ttl")
                            refusal <-
                                loadRuleSetPackage Nothing (target dir) >>= \case
                                    Left found -> pure found
                                    Right _ -> expectationFailure "the loader accepts it" >> fail "accepted"
                            let rendered = T.unpack (renderPackageRefusal refusal)
                            sign <- signRules (target dir) dir
                            refusedToSign dir sign
                            check <- checkRules (target dir) dir
                            refusedByCheck check
                            forM_ [sign, check] $ \run ->
                                linesWith [target dir, rendered] run `shouldSatisfy` ((== 1) . length)

examplesNotRun :: Spec
examplesNotRun =
    describe
        "examples-not-run: cwt does not run the examples of a package"
        $ it
            "uses a package whose examples do not hold, as the loader loaded it"
        $ withStage lastBreaks
        $ \dir -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            let examples = rules </> "examples" </> "payment-minimum"
            violating <- BS.readFile (examples </> "violating.hex")
            BS.readFile (examples </> "satisfying.hex")
                >>= BS.writeFile (examples </> "violating.hex")
            BS.writeFile (examples </> "satisfying.hex") violating
            package <- loaded rules
            examplesHold (checkPackageExamples package) `shouldBe` False
            -- the rule still fires on the bundle, whatever the examples say
            run <- checkRules rules dir
            refusedByCheck run
            linesWith ["violation", hexOf (identityOf (lastBreaks !! 2))] run
                `shouldSatisfy` (not . null)
            -- and a bundle that keeps it passes
            writeBundle dir allKeep
            ok <- checkRules rules dir
            packagePassOf rules ok

-- * The documentation

documented :: Spec
documented =
    describe
        "docs-point-at-spec: the pages describe a package and link its specification"
        $ do
            let specification =
                    "https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/"
            forM_ ["docs/bundle.md", "docs/wallet.md"] $ \page ->
                it (page <> " links the published specification") $ do
                    text <- readFile page
                    text `shouldSatisfy` isInfixOf specification
            it
                "docs/bundle.md states the identity setting, the lines, the examples and the statuses"
                $ do
                    text <- readFile "docs/bundle.md"
                    forM_
                        [ "--rules-identity"
                        , "CWT_RULES_IDENTITY"
                        , "rules-identity"
                        , "rule set: "
                        , "vocabulary"
                        , "does not run the examples"
                        , "identity mismatch"
                        ]
                        $ \needle -> text `shouldSatisfy` isInfixOf needle
                    -- the statuses of a package refusal and an identity mismatch
                    let near =
                            [ line
                            | line <- lines text
                            , "identity" `isInfixOf` line || "refus" `isInfixOf` line
                            ]
                    near `shouldSatisfy` any (isInfixOf "22")
                    near `shouldSatisfy` any (isInfixOf "25")
            it "docs/wallet.md names the identity setting" $ do
                text <- readFile "docs/wallet.md"
                text `shouldSatisfy` isInfixOf "--rules-identity"
