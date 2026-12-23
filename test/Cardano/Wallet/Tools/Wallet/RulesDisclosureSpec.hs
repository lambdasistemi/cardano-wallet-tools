{- |
Module      : Cardano.Wallet.Tools.Wallet.RulesDisclosureSpec
Description : check and sign say which rules were applied
License     : Apache-2.0

The programs are run as processes on a bundle, a vault and a rule set
package written for the run. What the loader of @cardano-ledger-rdf@ says
of the package (its name, version, identity and vocabulary) is obtained
from the loader at run time; the words the commands add to it, and the
pages that quote them, are the ones the issue names.
-}
module Cardano.Wallet.Tools.Wallet.RulesDisclosureSpec (spec) where

import Control.Monad (forM_)
import Data.List
    ( elemIndex
    , findIndex
    , isInfixOf
    , isPrefixOf
    , nub
    , sort
    )
import Data.Maybe (fromMaybe)
import Support.LocalOverlay (cwtBinary, viewBeforePassphrase)
import Support.RuleRuns
import Support.Rules
import Support.Wallet
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.RulesDisclosure: check and sign say which rules were applied"
        $ do
            checkSaysNoRules
            signSaysNoRulesBeforeUnlock
            packageLineSaysPin
            signRefusalNamesPackage
            statusesUnchanged
            docsQuoteTheBinary

-- * The words

-- | The line that says no rule set package was applied.
noRulesLine :: String
noRulesLine = "no rules applied"

-- | The line @cwt sign@ opens with, for the bundles of these specs.
networkLine :: String
networkLine = "network: Development network (magic 42)"

-- | What a pin adds to the identity of the package on a line.
matched, notPinned :: String
matched = ", identity matched"
notPinned = ", identity not pinned"

-- | The facts of the loader: name, version, identity, vocabulary IRI, its version.
data Facts = Facts
    { factName :: String
    , factVersion :: String
    , factIdentity :: String
    , factIri :: String
    , factVocabularyVersion :: String
    }

factsOf :: FilePath -> IO Facts
factsOf rules =
    packageFacts rules >>= \case
        [n, v, i, iri, vv] -> pure (Facts n v i iri vv)
        _ -> fail "the package facts are five strings"

{- | The line of @sign@: the loader's name, version and identity, then what
the pin says.
-}
signLineOf :: Facts -> String -> String
signLineOf f pin =
    "rule set: "
        <> unwords [factName f, factVersion f, factIdentity f]
        <> pin

-- | The line of @bundle check@: the same, then the vocabulary.
checkLineOf :: Facts -> String -> String
checkLineOf f pin =
    signLineOf f pin
        <> ", vocabulary "
        <> unwords [factIri f, factVocabularyVersion f]

-- * The ways a pin is given

{- | The three places a pin comes from: the flag, the variable and the
configuration key, each as the environment and the arguments to add.
-}
pinSources
    :: FilePath -> String -> IO [(String, [(String, String)], [String])]
pinSources dir identity = do
    writeFile
        (dir </> "pin.yaml")
        ("rules-identity: " <> identity <> "\n")
    pure
        [ ("a flag", [], ["--rules-identity", identity])
        ,
            ( "a variable"
            , [("CWT_RULES_IDENTITY", identity)]
            , []
            )
        ,
            ( "a configuration key"
            , [("CWT_CONFIG_FILE", dir </> "pin.yaml")]
            , []
            )
        ]

-- * The commands

checkArgs :: FilePath -> [String]
checkArgs dir = ["bundle", "check", dir </> "bundle.json"]

checkWithRules
    :: [(String, String)] -> [String] -> FilePath -> FilePath -> IO Run
checkWithRules environment extra rules dir =
    viaCwtEnv
        ([("CWT_RULES", rules)] <> environment)
        (checkArgs dir <> extra)

{- | @sign@ under the package; the witness files an earlier run left in the
directory are removed first, as @sign@ refuses to write over them.
-}
signWithRules
    :: [(String, String)] -> [String] -> FilePath -> FilePath -> IO Run
signWithRules environment extra rules dir = do
    left <- witnesses dir
    mapM_ (removeFile . (dir </>)) left
    signWith
        ([("CWT_RULES", rules)] <> environment)
        dir
        (vaultArgs dir)
        extra

-- | The lines of standard error.
errLines :: Run -> [String]
errLines = lines . runErr

-- | The position of the first line with the piece in it.
positionOf :: String -> Run -> Maybe Int
positionOf piece = findIndex (piece `isInfixOf`) . errLines

-- | The lines of standard error that start the line of a package.
ruleSetLines :: Run -> [String]
ruleSetLines = filter ("rule set: " `isPrefixOf`) . errLines

-- * check-says-no-rules

checkSaysNoRules :: Spec
checkSaysNoRules =
    describe
        "check-says-no-rules: bundle check with no package says so on standard error"
        $ do
            it
                "prints the line and nothing else, the summary staying on standard output"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    run <- viaCwtEnv [] (checkArgs dir)
                    runExit run `shouldBe` ExitSuccess
                    errLines run `shouldBe` [noRulesLine, "context: none in use"]
                    control <- checkWithRules [] [] rules dir
                    -- the summary is the one the same bundle gets under a package
                    runOut run `shouldBe` runOut control
                    lines (runOut run)
                        `shouldSatisfy` \case
                            [line] -> "ok: transactions=3 " `isPrefixOf` line
                            _ -> False
            it "prints it whatever the outcome of the bundle, before the refusal" $
                withStage allKeep $ \dir -> do
                    writeFile (dir </> "bundle.json") "not a bundle"
                    run <- viaCwtEnv [] (checkArgs dir)
                    refusedByCheck run
                    length (filter (== noRulesLine) (errLines run)) `shouldBe` 1
                    take 1 (errLines run) `shouldBe` [noRulesLine]
            it "is absent when a package was applied, pinned or not" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    unpinned <- checkWithRules [] [] rules dir
                    runExit unpinned `shouldBe` ExitSuccess
                    runErr unpinned `shouldSatisfy` (not . isInfixOf noRulesLine)
                    forM_ sources $ \(_, environment, flags) -> do
                        pinned <- checkWithRules environment flags rules dir
                        runExit pinned `shouldBe` ExitSuccess
                        runErr pinned `shouldSatisfy` (not . isInfixOf noRulesLine)
            it "is absent when the package is refused: no rules were not the case" $
                withStage allKeep $ \dir -> do
                    run <- checkWithRules [] [] (dir </> "no-such-package") dir
                    refusedByCheck run
                    runErr run `shouldSatisfy` (not . isInfixOf noRulesLine)

-- * sign-says-no-rules-before-unlock

signSaysNoRulesBeforeUnlock :: Spec
signSaysNoRulesBeforeUnlock =
    describe
        "sign-says-no-rules-before-unlock: sign with no package says so right after the network line, before the key is opened"
        $ do
            it "follows the network line, before the passphrase is asked for" $
                withStage allKeep $ \dir -> do
                    run <-
                        signWith
                            []
                            dir
                            [ "--signing-key-vault"
                            , dir </> "fixed.age"
                            , "--passphrase-fd"
                            , "900"
                            ]
                            []
                    -- the passphrase cannot be read: the view is all there is
                    refusedToSign dir run
                    take 2 (errLines run) `shouldBe` [networkLine, noRulesLine]
                    positionOf "cannot read the passphrase" run
                        `shouldSatisfy` maybe False (> 1)
            it
                "is out while the program waits for the passphrase, before it is read"
                $ withStage allKeep
                $ \dir -> do
                    exe <- cwtBinary
                    -- descriptor 3 is a pipe nothing writes to: whatever was
                    -- printed was printed before the passphrase was read
                    (printed, waiting) <-
                        viewBeforePassphrase
                            dir
                            exe
                            []
                            [ "sign"
                            , dir </> "bundle.json"
                            , "--signing-key-vault"
                            , dir </> "fixed.age"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    waiting `shouldBe` True
                    take 2 (lines printed) `shouldBe` [networkLine, noRulesLine]
                    printed `shouldSatisfy` (not . isInfixOf "signing with")
            it
                "the same wait, with a package, shows the package line in its place (control)"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    exe <- cwtBinary
                    (printed, waiting) <-
                        viewBeforePassphrase
                            dir
                            exe
                            [("CWT_RULES", rules)]
                            [ "sign"
                            , dir </> "bundle.json"
                            , "--signing-key-vault"
                            , dir </> "fixed.age"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    waiting `shouldBe` True
                    take 2 (lines printed)
                        `shouldSatisfy` \case
                            [network, line] ->
                                network == networkLine
                                    && "rule set: " `isPrefixOf` line
                            _ -> False
                    printed `shouldSatisfy` (not . isInfixOf noRulesLine)
            it "is out before a key file that cannot be opened is refused" $
                withStage allKeep $ \dir -> do
                    run <-
                        signWith
                            []
                            dir
                            ["--signing-key", dir </> "absent.skey"]
                            []
                    refusedToSign dir run
                    take 2 (errLines run) `shouldBe` [networkLine, noRulesLine]
                    -- and the refusal of the key file comes after them
                    positionOf "absent.skey" run
                        `shouldSatisfy` maybe False (> 1)
            forM_ [("a vault", vaultArgs), ("a key file", keyFileArgs)] $
                \(label, signer) ->
                    it
                        ( "follows the network line and comes before the signer, with " <> label
                        )
                        $ withStage allKeep
                        $ \dir -> do
                            run <- signWith [] dir (signer dir) []
                            signed dir 3 run
                            take 2 (errLines run) `shouldBe` [networkLine, noRulesLine]
                            length (filter (== noRulesLine) (errLines run))
                                `shouldBe` 1
                            let signing = positionOf "signing with" run
                            signing `shouldSatisfy` maybe False (> 1)
                            runOut run `shouldSatisfy` (not . isInfixOf noRulesLine)
            it "is absent when a package was applied, pinned or not" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    unpinned <- signWithRules [] [] rules dir
                    signed dir 3 unpinned
                    runErr unpinned `shouldSatisfy` (not . isInfixOf noRulesLine)
                    forM_ sources $ \(_, environment, flags) -> do
                        pinned <- signWithRules environment flags rules dir
                        runErr pinned `shouldSatisfy` (not . isInfixOf noRulesLine)

-- * package-line-says-pin

packageLineSaysPin :: Spec
packageLineSaysPin =
    describe
        "package-line-says-pin: the rule set line says whether the identity was pinned"
        $ do
            it
                "bundle check, unpinned: the identity part ends with the words, the vocabulary after"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    run <- checkWithRules [] [] rules dir
                    runExit run `shouldBe` ExitSuccess
                    ruleSetLines run `shouldBe` [checkLineOf facts notPinned]
                    errLines run
                        `shouldBe` [checkLineOf facts notPinned, "context: none in use"]
            it "bundle check, pinned from the flag, the variable and the key" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    forM_ sources $ \(_, environment, flags) -> do
                        run <- checkWithRules environment flags rules dir
                        runExit run `shouldBe` ExitSuccess
                        errLines run
                            `shouldBe` [checkLineOf facts matched, "context: none in use"]
            it "sign, unpinned: the line ends with the words, with no vocabulary" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    run <- signWithRules [] [] rules dir
                    signed dir 3 run
                    ruleSetLines run `shouldBe` [signLineOf facts notPinned]
                    take 2 (errLines run)
                        `shouldBe` [networkLine, signLineOf facts notPinned]
            it "sign, pinned from the flag, the variable and the key" $
                withStage allKeep $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    forM_ sources $ \(_, environment, flags) -> do
                        run <- signWithRules environment flags rules dir
                        signed dir 3 run
                        ruleSetLines run `shouldBe` [signLineOf facts matched]
                        take 2 (errLines run)
                            `shouldBe` [networkLine, signLineOf facts matched]
            it
                "a pin that does not match is refused with the loader's reason and no such line"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    let other = "sha256:" <> replicate 64 (otherDigit facts)
                    check <-
                        checkWithRules [] ["--rules-identity", other] rules dir
                    refusedByCheck check
                    sign <- signWithRules [] ["--rules-identity", other] rules dir
                    refusedToSign dir sign
                    forM_ [check, sign] $ \run -> do
                        runErr run `shouldSatisfy` isInfixOf "identity mismatch"
                        runErr run `shouldSatisfy` (not . isInfixOf matched)
                        runErr run `shouldSatisfy` (not . isInfixOf noRulesLine)
  where
    otherDigit facts =
        if take 1 (drop 7 (factIdentity facts)) == "0" then '1' else '0'

-- * sign-refusal-names-package

signRefusalNamesPackage :: Spec
signRefusalNamesPackage =
    describe
        "sign-refusal-names-package: sign refused by the rules names the package before the violations"
        $ do
            it "prints the rule set line, unpinned, before the violation lines" $
                withStage lastBreaks $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    run <- signWithRules [] [] rules dir
                    refusedToSign dir run
                    named (signLineOf facts notPinned) run
            it "prints it, pinned, before the violation lines" $
                withStage lastBreaks $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    forM_ sources $ \(_, environment, flags) -> do
                        run <- signWithRules environment flags rules dir
                        refusedToSign dir run
                        named (signLineOf facts matched) run
            it "bundle check names the same package, pin included, as sign does" $
                withStage lastBreaks $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    forM_ sources $ \(_, environment, flags) -> do
                        run <- checkWithRules environment flags rules dir
                        refusedByCheck run
                        named (checkLineOf facts matched) run
                    unpinned <- checkWithRules [] [] rules dir
                    refusedByCheck unpinned
                    named (checkLineOf facts notPinned) unpinned
  where
    -- the line is once on standard error and is before every violation
    named line run = do
        length (filter (== line) (errLines run)) `shouldBe` 1
        let violations =
                [ n
                | (n, l) <- zip [0 :: Int ..] (errLines run)
                , "violation" `isInfixOf` l
                ]
            at = fromMaybe (-1) (elemIndex line (errLines run))
        violations `shouldSatisfy` (not . null)
        at `shouldSatisfy` (>= 0)
        forM_ violations $ \n -> at `shouldSatisfy` (< n)

-- * exit-statuses-unchanged

statusesUnchanged :: Spec
statusesUnchanged =
    describe
        "exit-statuses-unchanged: 0 passing, 22 refused check, 25 refused sign, 1 usage, whatever is said"
        $ do
            forM_
                [ ("no package", Nothing)
                , ("a package", Just False)
                , ("a pinned package", Just True)
                ]
                $ \(label, how) -> do
                    it ("a passing bundle: check 0, sign 0, with " <> label) $
                        withStage allKeep $ \dir -> do
                            (environment, flags) <- setup dir how
                            check <- viaCwtEnv environment (checkArgs dir <> flags)
                            sign <-
                                signWith
                                    environment
                                    dir
                                    (vaultArgs dir)
                                    flags
                            (runExit check, runExit sign)
                                `shouldBe` (ExitSuccess, ExitSuccess)
                            lines (runOut check)
                                `shouldSatisfy` ((== 1) . length)
                            length <$> witnesses dir `shouldReturn` 3
                    it
                        ( "a refused bundle: check 22, sign 25 with a bundle that is no bundle, with "
                            <> label
                        )
                        $ withStage allKeep
                        $ \dir -> do
                            (environment, flags) <- setup dir how
                            writeFile (dir </> "bundle.json") "not a bundle"
                            check <- viaCwtEnv environment (checkArgs dir <> flags)
                            sign <-
                                signWith
                                    environment
                                    dir
                                    (vaultArgs dir)
                                    flags
                            refusedByCheck check
                            refusedToSign dir sign
            it
                "rules that refuse the bundle: check 22, sign 25, nothing on standard output"
                $ withStage lastBreaks
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    check <- checkWithRules [] [] rules dir
                    sign <- signWithRules [] [] rules dir
                    refusedByCheck check
                    refusedToSign dir sign
            it
                "a pin with no package is a usage error, 1, and says nothing of rules applied"
                $ withStage allKeep
                $ \dir -> do
                    check <-
                        viaCwtEnv
                            []
                            (checkArgs dir <> ["--rules-identity", "sha256:" <> replicate 64 'a'])
                    sign <-
                        signWith
                            []
                            dir
                            (vaultArgs dir)
                            ["--rules-identity", "sha256:" <> replicate 64 'a']
                    forM_ [check, sign] $ \run -> do
                        runExit run `shouldBe` ExitFailure 1
                        runOut run `shouldBe` ""
                        runErr run `shouldSatisfy` (not . isInfixOf noRulesLine)
            it
                "what the commands say about the rules never goes to standard output"
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    none <- viaCwtEnv [] (checkArgs dir)
                    some <- checkWithRules [] [] rules dir
                    signNone <- signWith [] dir (vaultArgs dir) []
                    forM_ [none, some, signNone] $ \run -> do
                        runOut run `shouldSatisfy` (not . isInfixOf noRulesLine)
                        runOut run `shouldSatisfy` (not . isInfixOf "rule set:")
                        runOut run `shouldSatisfy` (not . isInfixOf "identity")
  where
    setup dir how = case how of
        Nothing -> pure ([], [])
        Just pinned -> do
            rules <- writeRuleSet (dir </> "set") paymentRules
            facts <- factsOf rules
            pure
                ( [("CWT_RULES", rules)]
                , concat [["--rules-identity", factIdentity facts] | pinned]
                )

-- * docs

{- | The lines of a page that are a line the commands print: after a fence
or an indentation, a line that is @no rules applied@ or starts with
@rule set: @.
-}
quotedLines :: String -> [String]
quotedLines page =
    [ s
    | line <- lines page
    , let s = dropWhile (== ' ') line
    , s == noRulesLine || "rule set: " `isPrefixOf` s
    ]

{- | A quoted line with its placeholders replaced by the facts of a
package: @<name>@, @<version>@, @<identity>@, @<iri>@ and
@<vocabulary version>@.
-}
instantiated :: Facts -> String -> String
instantiated f = go
  where
    go [] = []
    go text@(c : rest) =
        case [ (length key, value)
             | (key, value) <-
                [ ("<name>", factName f)
                , ("<version>", factVersion f)
                , ("<identity>", factIdentity f)
                , ("<iri>", factIri f)
                , ("<vocabulary version>", factVocabularyVersion f)
                ]
             , key `isPrefixOf` text
             ] of
            (n, value) : _ -> value <> go (drop n text)
            [] -> c : go rest

docsQuoteTheBinary :: Spec
docsQuoteTheBinary =
    describe
        "docs: the pages quote the lines the binary prints, each of them"
        $ forM_ ["docs/bundle.md", "docs/wallet.md"]
        $ \page ->
            it
                ( page
                    <> " quotes the five lines, and each quoted line is one the binary printed"
                )
                $ withStage allKeep
                $ \dir -> do
                    rules <- writeRuleSet (dir </> "set") paymentRules
                    facts <- factsOf rules
                    sources <- pinSources dir (factIdentity facts)
                    let pinFlag = [fl | (_, _, fl) <- take 1 sources]
                    none <- viaCwtEnv [] (checkArgs dir)
                    unpinnedCheck <- checkWithRules [] [] rules dir
                    pinnedCheck <-
                        checkWithRules [] (concat pinFlag) rules dir
                    unpinnedSign <- signWithRules [] [] rules dir
                    pinnedSign <-
                        signWithRules [] (concat pinFlag) rules dir
                    let expected =
                            [ noRulesLine
                            , checkLineOf facts notPinned
                            , checkLineOf facts matched
                            , signLineOf facts notPinned
                            , signLineOf facts matched
                            ]
                    text <- readFile page
                    let quoted = nub (map (instantiated facts) (quotedLines text))
                    -- the page quotes each of the five lines, and no other
                    sort quoted `shouldBe` sort expected
                    -- and the five lines are the first of what check prints, and
                    -- the ones right after the network line of what sign prints
                    let signs = [unpinnedSign, pinnedSign]
                        printed =
                            [ concat (take 1 (errLines run))
                            | run <- [none, unpinnedCheck, pinnedCheck]
                            ]
                                <> [ concat (take 1 (drop 1 (errLines run)))
                                   | run <- signs
                                   ]
                    map (take 1 . errLines) signs
                        `shouldBe` [[networkLine], [networkLine]]
                    printed `shouldBe` expected
