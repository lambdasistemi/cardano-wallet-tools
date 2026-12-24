{-# LANGUAGE DataKinds #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.BeforeSigningSpec
Description : What a signer reads right before the passphrase
License     : Apache-2.0

The block above the prompt, the expected key of a vault and the checks
of the key that signs, and the prompt. The expected lines are typed
here; every address, identity and key they name comes from the keys and
transactions of the test.
-}
module Cardano.Wallet.Tools.Wallet.BeforeSigningSpec (spec) where

import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , SignKeyDSIGN
    , rawDeserialiseVerKeyDSIGN
    )
import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (KeyHash (..), VKey (..), hashKey)
import Cardano.Tx.RuleSet
    ( PackageIdentity
    , parsePackageIdentity
    )
import Cardano.Wallet.Tools.Sign (Signer (..))
import Cardano.Wallet.Tools.Vault.Payload (signerFromKey)
import Cardano.Wallet.Tools.Wallet.Command.Sign
    ( SignOptions (..)
    , runSignWith
    )
import Cardano.Wallet.Tools.Wallet.Context (ContextSettings (..))
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( PassphraseChoice (..)
    )
import Cardano.Wallet.Tools.Wallet.Settings (SignerSource (..))
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (forM_, void, when, (<=<))
import Data.Aeson (object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.Char (chr, ord)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Support.BeforeSigning
import Support.Context
    ( PassRun (..)
    , PinEntry (..)
    , Stage (..)
    , bundleWithSigner
    , commitByHand
    , committedIn
    , consumed
    , contextAt
    , errLines
    , layerJson
    , mainnetAddressOf
    , namedPackage
    , readConfig
    , testKey
    , untouched
    )
import Support.Ledger
    ( fixedKey
    , hexOf
    , keyHashBytes
    , strangerKey
    , thirdKey
    , verKeyBytes
    )
import Support.Offline (skeyEnvelope, writeVaultFrom, writeVaultOf)
import Support.Offline qualified as Offline
import Support.RuleRuns (allKeep, witnesses)
import Support.SignViewNames (bareIdentifiers)
import Support.Terminal (Outcome (..), inOrder)
import Support.Wallet (Run (..))
import System.Directory
    ( createDirectoryIfMissing
    , createFileLink
    , listDirectory
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.BeforeSigning: what a signer reads right before the passphrase"
        $ do
            theBlock
            oneLineEach
            ruleLines
            expectedKey
            unknownKey
            recordMatching
            unlistedExpected
            openedKey
            plainKey
            variableRefused
            nothingSecretPrinted
            thePrompt
            onATerminal

-- * Helpers

identities :: [String]
identities = map txIdentity allKeep

unlistedRefusal :: String -> String -> String
unlistedRefusal vault shown =
    "cwt: No matching signer. No witness written. The address recorded for the vault "
        <> vault
        <> ", "
        <> shown
        <> ", is not among the bundle's signers: check your role and the bundle with whoever sent it"

otherKeyRefusal :: String -> String -> String -> String
otherKeyRefusal vault expected held =
    "cwt: The vault opened to another key than expected. No witness written. Expected "
        <> expected
        <> ", as your context layer records; the vault "
        <> vault
        <> " holds "
        <> held

unnamed :: String -> String
unnamed address = address <> " (unnamed)"

mine :: String -> String
mine address = address <> " (signer.payer [mine])"

signer :: Int -> String -> String
signer n shown = shown <> " [bundle signer " <> show n <> "]"

fixedOn, strangerOn, thirdOn :: String
fixedOn = addressOn testnet fixedKey
strangerOn = addressOn testnet strangerKey
thirdOn = addressOn testnet thirdKey

-- | A refusal of @sign@: status 25, nothing printed, no witness.
refused :: Stage -> PassRun -> Expectation
refused stage run = do
    runExit (passRun run) `shouldBe` ExitFailure 25
    runOut (passRun run) `shouldBe` ""
    witnesses (stageDir stage) `shouldReturn` []

signedAll :: Stage -> PassRun -> Expectation
signedAll stage run = do
    (runExit (passRun run), runErr (passRun run))
        `shouldSatisfy` ((== ExitSuccess) . fst)
    sort <$> witnesses (stageDir stage)
        `shouldReturn` sort [i <> ".witness" | i <- identities]

-- | The view of the run was never written.
noView :: Run -> Expectation
noView run =
    runErr run `shouldSatisfy` (not . isInfixOf "transaction 1 of")

theBlockOf :: PassRun -> IO [String]
theBlockOf = blockOf . errLines . passRun

-- | The line of the block about the signing key.
keyLineOf :: [String] -> [String]
keyLineOf = filter ("  signing key: " `isPrefixOf`)

-- | A second witness directory, so that one stage can sign twice.
into :: String -> [String]
into directory = ["--out", directory]

-- * The block

theBlock :: Spec
theBlock = describe "facts-above-the-prompt" $ do
    it
        "says every transaction, the network, the rules, the vault, the key and what signing does, right before the signer is opened"
        $ withSignStage
        $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            run <- signOnDescriptor stage "fixed.age" []
            signedAll stage run
            block <- theBlockOf run
            block
                `shouldBe` ( [blockHeader]
                                <> ["  transaction: " <> i | i <- identities]
                                <> [ "  network: Development network (magic 42)"
                                   , noRulesWarning
                                   , "  vault: fixed.age"
                                   , unknownLine
                                   , writesLine "."
                                   ]
                           )
            take 1 (afterBlock (errLines (passRun run)))
                `shouldBe` ["cwt: signing with vault fixed.age, no identity, bundle signer 1"]
    it "names the directory the witnesses go to" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            run <- signOnDescriptor stage "fixed.age" (into "out")
            block <- theBlockOf run
            block `shouldSatisfy` elem (writesLine "out")
    it "says the identity --vault-identity chose" $
        withSignStage $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "both.age")
                Offline.secretText
                (identitiesVault [("work", fixedKey), ("cold", strangerKey)])
            run <-
                signOnDescriptor
                    stage
                    "both.age"
                    ["--vault-identity", "work"]
            signedAll stage run
            block <- theBlockOf run
            block `shouldSatisfy` elem "  vault: both.age, identity work"

    it "says the same from the development variable, with no terminal" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            descriptor <- signOnDescriptor stage "fixed.age" (into "a")
            -- a session of its own: there is no terminal to ask
            variable <-
                cwtAt
                    stage
                    [("CWT_PASSPHRASE", BC.unpack Offline.secretText)]
                    (signArguments "fixed.age" <> into "a2")
            runExit variable `shouldBe` ExitSuccess
            expected <- theBlockOf descriptor
            seen <- blockOf (errLines variable)
            expected `shouldSatisfy` (not . null)
            map (replaceEnd "in a and" "in a2 and") expected
                `shouldBe` seen
            forM_ ["passphrase:", "Enter its passphrase", "refuse"] $
                \asked ->
                    runErr variable
                        `shouldSatisfy` (not . isInfixOf asked)
  where
    replaceEnd from to text
        | from `isInfixOf` text = go text
        | otherwise = text
      where
        go s@(c : rest)
            | from `isPrefixOf` s = to <> drop (length from) s
            | otherwise = c : go rest
        go [] = []

-- * One line for each fact

{- | A name that would write a line of its own, shaped like the line that
says which key signs.
-}
forging :: String -> String
forging name = name <> "\n  signing key: forged"

-- | What the block shows of it: the same words, on one line.
flattened :: String -> String
flattened name = name <> "   signing key: forged"

oneLineEach :: Spec
oneLineEach = describe "facts-above-the-prompt on one line each" $ do
    it "keeps a vault's name and the witness directory on their lines" $
        withSignStage $ \stage -> do
            let name = forging "a" <> ".age"
            writeVaultOf (stageDir stage </> name) fixedKey
            run <- signOnDescriptor stage name (into (forging "w"))
            runExit (passRun run) `shouldBe` ExitSuccess
            theBlockOf run
                `shouldReturn` blockSaying
                    [ "  vault: " <> flattened "a" <> ".age"
                    , unknownLine
                    , writesLine (flattened "w")
                    ]
            announcedAs run $
                "vault " <> flattened "a" <> ".age, no identity"
    it "keeps an identity label on the vault's line" $
        withSignStage $ \stage -> do
            let label = forging "work"
            writeVaultFrom
                (stageDir stage </> "two.age")
                Offline.secretText
                (identitiesVault [(label, fixedKey)])
            run <-
                signOnDescriptor
                    stage
                    "two.age"
                    ["--vault-identity", label]
            runExit (passRun run) `shouldBe` ExitSuccess
            theBlockOf run
                `shouldReturn` blockSaying
                    [ "  vault: two.age, identity " <> flattened "work"
                    , unknownLine
                    , writesLine "."
                    ]
            announcedAs run $
                "vault two.age, identity " <> flattened "work"
    it "keeps a key file's name on its line" $
        withSignStage $ \stage -> do
            let name = forging "k" <> ".skey"
            BS.writeFile (stageDir stage </> name) (skeyEnvelope fixedKey)
            run <-
                onDescriptor
                    stage
                    ["sign", "bundle.json", "--signing-key", name]
            signedAll stage run
            theBlockOf run
                `shouldReturn` blockSaying
                    [ "  key file: " <> flattened "k" <> ".skey"
                    , "  signing key: " <> signer 1 (unnamed fixedOn)
                    , writesLine "."
                    ]
            announcedAs run $ "key file " <> flattened "k" <> ".skey"
  where
    -- after unlocking too, a name writes no line of its own
    announcedAs run used = do
        let said = errLines (passRun run)
        filter ("cwt: signing with" `isPrefixOf`) said
            `shouldBe` [ "cwt: signing with "
                            <> used
                            <> ", bundle signer 1"
                       ]
        said `shouldSatisfy` notElem "  signing key: forged"
    blockSaying rest =
        [blockHeader]
            <> ["  transaction: " <> i | i <- identities]
            <> [ "  network: Development network (magic 42)"
               , noRulesWarning
               ]
            <> rest

-- * The rules line

ruleLines :: Spec
ruleLines = describe "no-rules-warned and pin-state-said" $ do
    it
        "repeats the view's rule set line, and asks to compare an identity that was not pinned"
        $ withSignStage
        $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            package <- namedPackage (stageDir stage) "payments"
            let rules = ["--rules", pinDirectory package]
            unpinned <-
                signOnDescriptor stage "fixed.age" (rules <> into "a")
            pinned <-
                signOnDescriptor
                    stage
                    "fixed.age"
                    ( rules
                        <> ["--rules-identity", pinIdentity package]
                        <> into "b"
                    )
            forM_ [unpinned, pinned] $ \run -> do
                block <- theBlockOf run
                let viewLines =
                        filter ("rule set: " `isPrefixOf`) (errLines (passRun run))
                length viewLines `shouldBe` 1
                forM_ viewLines $ \l ->
                    block `shouldSatisfy` elem ("  " <> l)
                block `shouldSatisfy` notElem noRulesWarning
            unpinnedBlock <- theBlockOf unpinned
            pinnedBlock <- theBlockOf pinned
            unpinnedBlock
                `shouldSatisfy` elem compareIdentityLine
            unpinnedBlock
                `shouldSatisfy` any ("identity not pinned" `isSuffixOf`)
            pinnedBlock `shouldSatisfy` notElem compareIdentityLine
            pinnedBlock
                `shouldSatisfy` any ("identity matched" `isSuffixOf`)

    it "bundle check already says each of the three" $
        withSignStage $ \stage -> do
            package <- namedPackage (stageDir stage) "payments"
            let check extra = do
                    run <-
                        cwtAt
                            stage
                            []
                            (["bundle", "check", "bundle.json"] <> extra)
                    runExit run `shouldBe` ExitSuccess
                    pure (runErr run <> runOut run)
                rules = ["--rules", pinDirectory package]
            none <- check []
            none `shouldSatisfy` isInfixOf "no rules applied"
            unpinned <- check rules
            unpinned `shouldSatisfy` isInfixOf "identity not pinned"
            pinned <-
                check (rules <> ["--rules-identity", pinIdentity package])
            pinned `shouldSatisfy` isInfixOf "identity matched"
            pinned `shouldSatisfy` (not . isInfixOf "not pinned")

-- * The expected key

expectedKey :: Spec
expectedKey = describe "expected-key-shown" $ do
    it
        "shows the recorded address, unnamed with no package, and its place among the signers"
        $ withSignStage
        $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["fixed.age", fixedOn]]
            run <- signOnDescriptor stage "fixed.age" []
            signedAll stage run
            block <- theBlockOf run
            keyLineOf block
                `shouldBe` [expectedLine (signer 1 (unnamed fixedOn))]
            bareIdentifiers block `shouldBe` []
            everyAddressLineSaysExpected fixedOn block
    it "names it as the view names it, under a package" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "stranger.age") strangerKey
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["stranger.age", strangerOn]]
            package <- namedPackage (stageDir stage) "payments"
            run <-
                signOnDescriptor
                    stage
                    "stranger.age"
                    ["--rules", pinDirectory package]
            signedAll stage run
            block <- theBlockOf run
            -- the view's signer list, whose line number is the place
            errLines (passRun run)
                `shouldSatisfy` elem ("  2: " <> mine strangerOn)
            keyLineOf block
                `shouldBe` [expectedLine (signer 2 (mine strangerOn))]
            filter (isInfixOf strangerOn) block `shouldBe` keyLineOf block
            bareIdentifiers block `shouldBe` []
    it "says so of an address of the other kind of network" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            let elsewhere = mainnetAddressOf fixedKey
            recordVaults stage [["fixed.age", elsewhere]]
            run <- signOnDescriptor stage "fixed.age" []
            signedAll stage run
            block <- theBlockOf run
            keyLineOf block
                `shouldBe` [ expectedLine
                                ( signer 1 (unnamed elsewhere)
                                    <> ", an address of another network with the same key"
                                )
                           ]
            everyAddressLineSaysExpected elsewhere block
    it "takes a recorded base address of a listed key for that key" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            let base =
                    bech32 "addr_test" $
                        serialiseAddr
                            ( Addr
                                Testnet
                                (KeyHashObj (hashOf fixedKey))
                                (StakeRefBase (KeyHashObj (hashOf thirdKey)))
                            )
            base `shouldNotBe` fixedOn
            recordVaults stage [["fixed.age", base]]
            run <- signOnDescriptor stage "fixed.age" []
            signedAll stage run
            block <- theBlockOf run
            keyLineOf block
                `shouldBe` [expectedLine (signer 1 (unnamed base))]

{- | A line of the block with the recorded address calls it expected, and
never says it signs.
-}
everyAddressLineSaysExpected :: String -> [String] -> Expectation
everyAddressLineSaysExpected address block = do
    let naming = filter (isInfixOf address) block
    naming `shouldSatisfy` (not . null)
    forM_ naming $ \l -> do
        l `shouldSatisfy` isInfixOf "expected"
        l `shouldSatisfy` (not . isInfixOf "signs")
        l `shouldSatisfy` (not . isInfixOf "signing with")

-- * No record

unknownKey :: Spec
unknownKey = describe "unknown-key-said" $ do
    it "says the key is unknown with no layer" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            run <- signOnDescriptor stage "fixed.age" []
            block <- theBlockOf run
            keyLineOf block `shouldBe` [unknownLine]
            block `shouldSatisfy` (not . any (isInfixOf "addr"))
    it "says the key is unknown with a layer that records nothing" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            recordVaults stage []
            run <- signOnDescriptor stage "fixed.age" []
            block <- theBlockOf run
            keyLineOf block `shouldBe` [unknownLine]
    it
        "names the identities under which the vault is recorded, and --vault-identity"
        $ withSignStage
        $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "one.age")
                Offline.secretText
                (identitiesVault [("work", fixedKey)])
            recordVaults
                stage
                [ ["one.age", fixedOn, "--vault-identity", "work"]
                , ["one.age", strangerOn, "--vault-identity", "cold"]
                ]
            listing stage allKeep testnet [strangerOn]
            run <- signOnDescriptor stage "one.age" []
            signedAll stage run
            block <- theBlockOf run
            keyLineOf block
                `shouldBe` [ unknownLine
                                <> "; your context layer records this vault under --vault-identity cold, work"
                           ]
            block `shouldSatisfy` (not . any (isInfixOf "addr"))
    it
        "does not say only those identities when a record without one is beside them"
        $ withSignStage
        $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "one.age")
                Offline.secretText
                (identitiesVault [("cold", fixedKey)])
            listing stage allKeep testnet [strangerOn]
            recordVaults
                stage
                [ ["one.age", fixedOn]
                , ["one.age", strangerOn, "--vault-identity", "work"]
                ]
            run <-
                signOnDescriptor
                    stage
                    "one.age"
                    ["--vault-identity", "cold"]
            signedAll stage run
            block <- theBlockOf run
            keyLineOf block
                `shouldBe` [ unknownLine
                                <> "; your context layer records this vault under --vault-identity work"
                           ]

-- * Which record is the vault's

{- | For each way of giving the path: whether the record is taken for the
vault's.
-}
matches
    :: Stage -> [String] -> IO [String]
matches stage = \case
    vault : extra -> do
        -- a directory of its own for each run of one stage
        n <- length <$> listDirectory (stageDir stage)
        run <-
            signOnDescriptor
                stage
                vault
                (extra <> into ("w" <> show n))
        keyLineOf <$> theBlockOf run
    [] -> fail "no vault given"

recordMatching :: Spec
recordMatching = describe "record-matched-exactly" $ do
    it "takes the path as cwt context vault writes it, and no other" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            createDirectoryIfMissing True (stageDir stage </> "sub")
            recordVaults stage [["fixed.age", fixedOn]]
            let recorded = [expectedLine (signer 1 (unnamed fixedOn))]
            matches stage ["fixed.age"] `shouldReturn` recorded
            matches stage ["./fixed.age"] `shouldReturn` recorded
            matches stage [stageDir stage </> "fixed.age"]
                `shouldReturn` recorded
            matches stage ["sub/../fixed.age"]
                `shouldReturn` [unknownLine]
    it "takes a record written with .. for that spelling" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            createDirectoryIfMissing True (stageDir stage </> "sub")
            recordVaults stage [["sub/../fixed.age", fixedOn]]
            matches stage ["sub/../fixed.age"]
                `shouldReturn` [expectedLine (signer 1 (unnamed fixedOn))]
            matches stage ["fixed.age"] `shouldReturn` [unknownLine]
    it "does not follow a link to the vault" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            createFileLink "fixed.age" (stageDir stage </> "link.age")
            recordVaults stage [["link.age", fixedOn]]
            matches stage ["link.age"]
                `shouldReturn` [expectedLine (signer 1 (unnamed fixedOn))]
            matches stage ["fixed.age"] `shouldReturn` [unknownLine]
    it "matches the label --vault-identity gave, and absent only absent" $
        withSignStage $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "both.age")
                Offline.secretText
                (identitiesVault [("work", fixedKey), ("cold", strangerKey)])
            listing stage allKeep testnet [strangerOn]
            recordVaults
                stage
                [ ["both.age", fixedOn, "--vault-identity", "work"]
                , ["both.age", strangerOn, "--vault-identity", "cold"]
                ]
            matches stage ["both.age", "--vault-identity", "cold"]
                `shouldReturn` [expectedLine (signer 2 (unnamed strangerOn))]
    it "takes a record without a label for no identity that is given" $
        withSignStage $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "one.age")
                Offline.secretText
                (identitiesVault [("work", fixedKey)])
            recordVaults stage [["one.age", fixedOn]]
            matches stage ["one.age", "--vault-identity", "work"]
                `shouldReturn` [unknownLine]
            matches stage ["one.age"]
                `shouldReturn` [expectedLine (signer 1 (unnamed fixedOn))]

-- * A recorded address that is no signer

unlistedExpected :: Spec
unlistedExpected = describe "unlisted-expected-key-refused" $ do
    it "refuses before the view, the passphrase unread" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            recordVaults stage [["fixed.age", strangerOn]]
            -- a witness path that is taken is not what is said
            run <- signOnDescriptor stage "fixed.age" []
            refused stage run
            errLines (passRun run)
                `shouldBe` [unlistedRefusal "fixed.age" (unnamed strangerOn)]
            untouched run
            noView (passRun run)
            forM_ identities $ \i ->
                writeFile (stageDir stage </> i <> ".witness") ""
            again <- signOnDescriptor stage "fixed.age" []
            errLines (passRun again)
                `shouldBe` [unlistedRefusal "fixed.age" (unnamed strangerOn)]
    it "never asks a person at a terminal" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            recordVaults stage [["fixed.age", strangerOn]]
            let said = unlistedRefusal "fixed.age" (unnamed strangerOn)
            -- the step: a run that asks instead shows what it asked
            outcome <- signOnTerminal stage "fixed.age" [] [(said, "")]
            ranExit (outcomeResult outcome) `shouldBe` 25
            ranOut (outcomeResult outcome) `shouldBe` ""
            terminalLines (outcomeTerminal outcome)
                `shouldBe` [said]
    it "shows the name the package and the own keys give it" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            recordVaults stage [["fixed.age", strangerOn]]
            package <- namedPackage (stageDir stage) "payments"
            run <-
                signOnDescriptor
                    stage
                    "fixed.age"
                    ["--rules", pinDirectory package]
            refused stage run
            errLines (passRun run)
                `shouldSatisfy` elem
                    (unlistedRefusal "fixed.age" (mine strangerOn))
    it "compares payment keys: the same bytes as a stake key are not it" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            let delegatedToFixed =
                    bech32 "addr_test" . serialiseAddr $
                        Addr
                            Testnet
                            (KeyHashObj (hashOf strangerKey))
                            (StakeRefBase (KeyHashObj (hashOf fixedKey)))
            signersAre stage (delegatedToFixed :| [])
            recordVaults stage [["fixed.age", fixedOn]]
            refusedAsUnlisted stage
    it "compares payment keys: the same bytes as a script are not it" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            signersAre stage (strangerOn :| [scriptOfFixed])
            recordVaults stage [["fixed.age", fixedOn]]
            refusedAsUnlisted stage
    it "takes a script of a listed key's bytes for no signer of the key" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            signersAre stage (strangerOn :| [scriptOfFixed])
            run <- signOnDescriptor stage "fixed.age" []
            refused stage run
            last (errLines (passRun run))
                `shouldSatisfy` isInfixOf "is not among the bundle's signers"
    forM_ [("a script", scriptOfFixed), ("a Byron", byron)] $
        \(what, recorded) ->
            it ("takes no record of " <> what <> " address") $
                withSignStage $ \stage -> do
                    writeVaultOf (stageDir stage </> "fixed.age") fixedKey
                    recordByHand stage recorded
                    run <- signOnDescriptor stage "fixed.age" []
                    refused stage run
                    runErr (passRun run)
                        `shouldSatisfy` isInfixOf recorded
                    untouched run
  where
    refusedAsUnlisted stage = do
        run <- signOnDescriptor stage "fixed.age" []
        refused stage run
        errLines (passRun run)
            `shouldBe` [unlistedRefusal "fixed.age" (unnamed fixedOn)]
        untouched run
    -- no command writes such a record: the layer is written by hand
    recordByHand stage recorded = do
        createDirectoryIfMissing True (stageLayer stage)
        BSL.writeFile (stageLayer stage </> "context.json") $
            layerJson
                []
                [ object
                    [ "vault" .= (stageDir stage </> "fixed.age")
                    , "address" .= recorded
                    ]
                ]
        writeFile (stageLayer stage </> "self.ttl") ""
        void (commitByHand stage (stageLayer stage))
    scriptOfFixed =
        bech32 "addr_test" . serialiseAddr $
            Addr
                Testnet
                ( ScriptHashObj
                    ( ScriptHash
                        ( fromMaybe (error "not a hash") $
                            hashFromBytes (keyHashBytes fixedKey)
                        )
                    )
                )
                StakeRefNull
    byron =
        "Ae2tdPvUPEZFRbyhz3cpfC2CumGzNkFBN2L42rcUc2yjQpEkxDbkPodpMAi"

-- * The key the vault opened to

{- | One vault recorded under two identities, each with its own key, the
records in either order of the file: looking up the first or the last of
the path, whatever the identity, is wrong in one of them.
-}
bothOrders :: [(String, [[String]])]
bothOrders =
    [ ("work recorded first", [work, cold])
    , ("cold recorded first", [cold, work])
    ]
  where
    work = ["fixed.age", fixedOn, "--vault-identity", "work"]
    cold = ["fixed.age", strangerOn, "--vault-identity", "cold"]

{- | One path recorded without a label and under @work@, each record
with its own key, in either order of the file.
-}
withAndWithoutLabel :: [(String, [[String]])]
withAndWithoutLabel =
    [ ("the one without first", [without, work])
    , ("the labelled one first", [work, without])
    ]
  where
    without = ["one.age", fixedOn]
    work = ["one.age", strangerOn, "--vault-identity", "work"]

{- | Each identity of 'bothOrders': the place of its recorded key among
the signers, that key, and the other identity's.
-}
recordedKeys
    :: [ ( String
         , Int
         , SignKeyDSIGN Ed25519DSIGN
         , SignKeyDSIGN Ed25519DSIGN
         )
       ]
recordedKeys =
    [ ("work", 1, fixedKey, strangerKey)
    , ("cold", 2, strangerKey, fixedKey)
    ]

openedKey :: Spec
openedKey = describe "opened-key-is-the-expected-one" $ do
    it "signs with the vault as recorded" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["fixed.age", fixedOn]]
            run <- signOnDescriptor stage "fixed.age" []
            signedAll stage run
    it "refuses a vault replaced by another listed signer's key" $
        replaced strangerKey
    it "refuses a vault replaced by a key that is no signer" $
        replaced thirdKey
    it
        "compares with the record of the label the vault opened to, when none matched before"
        $ withSignStage
        $ \stage -> do
            let sealed key =
                    writeVaultFrom
                        (stageDir stage </> "one.age")
                        Offline.secretText
                        (identitiesVault [("work", key)])
            sealed fixedKey
            listing stage allKeep testnet [strangerOn]
            recordVaults
                stage
                [["one.age", fixedOn, "--vault-identity", "work"]]
            control <- signOnDescriptor stage "one.age" (into "a")
            runExit (passRun control) `shouldBe` ExitSuccess
            sealed strangerKey
            run <- signOnDescriptor stage "one.age" []
            refused stage run
            errLines (passRun run)
                `shouldSatisfy` elem
                    ( otherKeyRefusal
                        "one.age"
                        (unnamed fixedOn)
                        (unnamed strangerOn)
                    )
            runErr (passRun run)
                `shouldSatisfy` (not . isInfixOf "signing with")
    forM_ bothOrders $ \(order, records) ->
        forM_ recordedKeys $ \(label, position, own, other) -> do
            let sealedWith vault entries =
                    writeVaultFrom
                        vault
                        Offline.secretText
                        (identitiesVault entries)
                recorded = addressOn testnet own
                held = addressOn testnet other
                told what =
                    what <> " " <> label <> ", " <> order
            it (told "refuses the other identity's key under") $
                withSignStage $ \stage -> do
                    let vault = stageDir stage </> "fixed.age"
                    sealedWith vault [(label, other)]
                    listing stage allKeep testnet [strangerOn]
                    recordVaults stage records
                    identity <- committedIdentity stage
                    outcome <-
                        onTerminal (stageDir stage) [(promptEnd, typed)] $
                            markingSign stage (Just identity)
                    outcomeResult outcome
                        `shouldBe` Left
                            ( T.pack . drop (length ("cwt: " :: String)) $
                                otherKeyRefusal
                                    vault
                                    (unnamed recorded)
                                    (unnamed held)
                            )
                    outcomeTerminal outcome
                        `shouldSatisfy` (not . isInfixOf "MARK")
                    witnesses (stageDir stage) `shouldReturn` []
            it (told "signs as recorded under") $
                withSignStage $ \stage -> do
                    sealedWith
                        (stageDir stage </> "fixed.age")
                        [(label, own)]
                    listing stage allKeep testnet [strangerOn]
                    recordVaults stage records
                    run <- signOnDescriptor stage "fixed.age" []
                    signedAll stage run
            it (told "expects before unlocking the record of the chosen") $
                withSignStage $ \stage -> do
                    sealedWith
                        (stageDir stage </> "fixed.age")
                        [("work", fixedKey), ("cold", strangerKey)]
                    listing stage allKeep testnet [strangerOn]
                    recordVaults stage records
                    run <-
                        signOnDescriptor
                            stage
                            "fixed.age"
                            ["--vault-identity", label]
                    signedAll stage run
                    block <- theBlockOf run
                    keyLineOf block
                        `shouldBe` [ expectedLine
                                        (signer position (unnamed recorded))
                                   ]
    forM_ withAndWithoutLabel $ \(order, records) -> do
        let sealedWork key stage =
                writeVaultFrom
                    (stageDir stage </> "one.age")
                    Offline.secretText
                    (identitiesVault [("work", key)])
            staged key stage = do
                sealedWork key stage
                listing stage allKeep testnet [strangerOn]
                recordVaults stage records
        it
            ( "signs as shown, with a record without a label beside the labelled one, "
                <> order
            )
            $ withSignStage
            $ \stage -> do
                staged fixedKey stage
                run <- signOnDescriptor stage "one.age" []
                signedAll stage run
                block <- theBlockOf run
                keyLineOf block
                    `shouldBe` [expectedLine (signer 1 (unnamed fixedOn))]
        it
            ( "refuses the labelled record's key when the other was shown, "
                <> order
            )
            $ withSignStage
            $ \stage -> do
                staged strangerKey stage
                run <- signOnDescriptor stage "one.age" []
                refused stage run
                errLines (passRun run)
                    `shouldSatisfy` elem
                        ( otherKeyRefusal
                            "one.age"
                            (unnamed fixedOn)
                            (unnamed strangerOn)
                        )
    it "refuses a vault of several identities with none chosen, as before" $
        withSignStage $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "both.age")
                Offline.secretText
                (identitiesVault [("work", fixedKey), ("cold", strangerKey)])
            recordVaults
                stage
                [["both.age", fixedOn, "--vault-identity", "work"]]
            run <- signOnDescriptor stage "both.age" []
            refused stage run
            errLines (passRun run)
                `shouldSatisfy` elem
                    "cwt: vault holds several identities, choose one with --vault-identity: cold, work; no witness written"
    it "keeps the bundle's signers next: a key that is none is refused" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "third.age") thirdKey
            run <- signOnDescriptor stage "third.age" []
            refused stage run
            last (errLines (passRun run))
                `shouldSatisfy` isPrefixOf
                    "cwt: No matching signer. No witness written."
            last (errLines (passRun run))
                `shouldSatisfy` isInfixOf thirdOn
            last (errLines (passRun run))
                `shouldSatisfy` isInfixOf (hexOf (keyHashBytes thirdKey))
            last (errLines (passRun run))
                `shouldSatisfy` isInfixOf "is not among the bundle's signers"
    it "keeps the layer's declared keys after the signers" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["stranger.age", strangerOn]]
            run <- signOnDescriptor stage "fixed.age" []
            refused stage run
            runErr (passRun run)
                `shouldSatisfy` isInfixOf
                    "is not one of the payment keys the context layer declares"
    it "asks the bundle's signers before the layer" $
        withSignStage $ \stage -> do
            -- a key that is neither listed nor declared
            writeVaultOf (stageDir stage </> "third.age") thirdKey
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["stranger.age", strangerOn]]
            run <- signOnDescriptor stage "third.age" []
            refused stage run
            consumed run
            last (errLines (passRun run))
                `shouldSatisfy` isPrefixOf
                    "cwt: No matching signer. No witness written."
            runErr (passRun run)
                `shouldSatisfy` (not . isInfixOf "context layer declares")
    it "asks the layer before the local overlay" $
        withSignStage $ \stage -> do
            -- a listed key; the layer and the overlay declare another
            package <- namedPackage (stageDir stage) "payments"
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            BS.writeFile
                (stageDir stage </> "stranger.skey")
                (skeyEnvelope strangerKey)
            listing stage allKeep testnet [strangerOn]
            recordVaults stage [["stranger.age", strangerOn]]
            overlay <-
                cwtAt
                    stage
                    []
                    [ "local-overlay"
                    , "--signing-key"
                    , "stranger.skey"
                    , "--network-magic"
                    , "42"
                    ]
            runExit overlay `shouldBe` ExitSuccess
            writeFile (stageDir stage </> "local.ttl") (runOut overlay)
            run <-
                signOnDescriptor
                    stage
                    "fixed.age"
                    [ "--rules"
                    , pinDirectory package
                    , "--local-overlay"
                    , "local.ttl"
                    ]
            refused stage run
            consumed run
            last (errLines (passRun run))
                `shouldSatisfy` isInfixOf
                    "is not one of the payment keys the context layer declares"
  where
    replaced other = withSignStage $ \stage -> do
        let vault = stageDir stage </> "fixed.age"
        writeVaultOf vault fixedKey
        listing stage allKeep testnet [strangerOn]
        recordVaults stage [["fixed.age", fixedOn]]
        writeVaultOf vault other
        run <- signOnDescriptor stage "fixed.age" []
        refused stage run
        let below = afterBlock (errLines (passRun run))
        below
            `shouldBe` [ otherKeyRefusal
                            "fixed.age"
                            (unnamed fixedOn)
                            (unnamed (addressOn testnet other))
                       ]

-- * A plain key file

plainKey :: Spec
plainKey = describe "plain-key-checked-first" $ do
    it "says the key file and the key, without expecting anything" $
        withKeyFile fixedKey $ \stage -> do
            -- a record of the path is for vaults and is not used
            recordVaults stage [["key.skey", strangerOn]]
            listing stage allKeep testnet [strangerOn]
            writeFile (stageLayer stage </> "self.ttl") ""
            _ <- contextAt stage ["commit"]
            run <- onDescriptor stage (signFile [])
            signedAll stage run
            block <- theBlockOf run
            block
                `shouldBe` ( [blockHeader]
                                <> ["  transaction: " <> i | i <- identities]
                                <> [ "  network: Development network (magic 42)"
                                   , noRulesWarning
                                   , "  key file: key.skey"
                                   , "  signing key: " <> signer 1 (unnamed fixedOn)
                                   , writesLine "."
                                   ]
                           )
            untouched run
    it "refuses a key that is no signer before the view" $
        withKeyFile thirdKey $ \stage -> do
            forM_ identities $ \i ->
                writeFile (stageDir stage </> i <> ".witness") ""
            run <- onDescriptor stage (signFile [])
            runExit (passRun run) `shouldBe` ExitFailure 25
            noView (passRun run)
            runErr (passRun run)
                `shouldSatisfy` isPrefixOf
                    "cwt: No matching signer. No witness written."
            runErr (passRun run)
                `shouldSatisfy` isInfixOf "is not among the bundle's signers"
    it "refuses a key the layer does not declare before the view" $
        withKeyFile fixedKey $ \stage -> do
            recordVaults stage [["stranger.age", strangerOn]]
            listing stage allKeep testnet [strangerOn]
            run <- onDescriptor stage (signFile [])
            refused stage run
            noView (passRun run)
            runErr (passRun run)
                `shouldSatisfy` isInfixOf
                    "is not one of the payment keys the context layer declares"
    forM_
        [
            ( "nowhere.skey"
            , "cwt: cannot read the signing key file: nowhere.skey"
            )
        , ("bad.skey", "cwt: not a payment signing key: bad.skey")
        ]
        $ \(file, cause) ->
            it ("says no witness was written of " <> file) $
                withSignStage $ \stage -> do
                    writeFile (stageDir stage </> "bad.skey") "{}\n"
                    run <-
                        onDescriptor
                            stage
                            ["sign", "bundle.json", "--signing-key", file]
                    refused stage run
                    untouched run
                    errLines (passRun run)
                        `shouldBe` [cause <> "; no witness written"]
  where
    signFile extra =
        ["sign", "bundle.json", "--signing-key", "key.skey"] <> extra
    withKeyFile key action = withSignStage $ \stage -> do
        BS.writeFile (stageDir stage </> "key.skey") (skeyEnvelope key)
        action stage

-- * The development variable

{- | A refusal of the variable is a refusal of reading the passphrase:
it says, in @sign@, that no witness was written.
-}
variableRefused :: Spec
variableRefused = describe "no-witness-said, of the variable" $ do
    let empty =
            "cwt: CWT_PASSPHRASE is set but empty: give it a passphrase, or unset it; no witness written"
        onPublic =
            "but the variable is for development networks only: unset it and type the passphrase, or name --passphrase-fd; no witness written"
    it "says so when the variable is empty" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            run <-
                cwtAt
                    stage
                    [("CWT_PASSPHRASE", "")]
                    (signArguments "fixed.age")
            runExit run `shouldBe` ExitFailure 25
            errLines run `shouldBe` [empty]
            witnesses (stageDir stage) `shouldReturn` []
    it "says so when the network does not allow the variable" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            listing stage allKeep 1 [] -- preprod, a public network
            run <-
                cwtAt
                    stage
                    [("CWT_PASSPHRASE", BC.unpack Offline.secretText)]
                    (signArguments "fixed.age")
            runExit run `shouldBe` ExitFailure 25
            case errLines run of
                [l] -> l `shouldSatisfy` isSuffixOf onPublic
                other -> other `shouldBe` [onPublic]
            witnesses (stageDir stage) `shouldReturn` []

-- * Nothing secret is written

{- | Every run of this file is examined by the helpers it goes through.
An extended key signs here, so that one is there to be written; and the
look itself is shown to find what it looks for.
-}
nothingSecretPrinted :: Spec
nothingSecretPrinted = describe "nothing-secret-printed" $ do
    it "signs with an extended key, on a descriptor and a terminal" $
        withSignStage $ \stage -> do
            payload <- extendedPayload
            (_, keyHash) <- either fail pure (extendedKey payload)
            hashed <-
                maybe (fail "no key hash") pure
                    . (hashFromBytes <=< eitherToMaybe . B16.decode)
                    $ BC.pack keyHash
            let address =
                    bech32 "addr_test" . serialiseAddr $
                        Addr Testnet (KeyHashObj (KeyHash hashed)) StakeRefNull
            signersAre stage (address :| [])
            writeVaultFrom
                (stageDir stage </> "extended.age")
                Offline.secretText
                payload
            run <- signOnDescriptor stage "extended.age" (into "a")
            runExit (passRun run) `shouldBe` ExitSuccess
            witnesses (stageDir stage </> "a")
                >>= (`shouldSatisfy` ((== 3) . length))
            outcome <-
                signOnTerminal
                    stage
                    "extended.age"
                    (into "b")
                    [(promptEnd, typed)]
            signedInto "b" allKeep (outcomeResult outcome)
    it "finds each secret of the list, in each way it may be written" $ do
        secrets <- fixtureSecrets
        let finds written names =
                secretsIn (BC.unpack written) `shouldReturn` names
        forM_ (concatMap waysToWrite secrets) $ uncurry finds
        -- as the files that hold them are written
        finds (skeyEnvelope fixedKey) ["the fixed key, as hex"]
        payload <- extendedPayload
        finds payload ["the extended key's text"]
  where
    eitherToMaybe = either (const Nothing) Just

-- * The prompt

promptEnd :: String
promptEnd = "? Enter its passphrase, or Ctrl-C to refuse: "

typed :: String
typed = BC.unpack Offline.secretText <> "\n"

thePrompt :: Spec
thePrompt = describe "prompt-names-what-is-signed" $ do
    it
        "names the transactions, the network and the vault, in any locale"
        $ withSignStage
        $ \stage -> do
            createDirectoryIfMissing True (stageDir stage </> "keys")
            writeVaultOf (stageDir stage </> "keys/payment.age") fixedKey
            let prompt =
                    "Sign 3 transactions, "
                        <> concatMap ((<> ", ") . shortIdentity) allKeep
                        <> "on a development network (magic 42) with payment.age"
                        <> promptEnd
            forM_ [("C", "a"), ("C.UTF-8", "b")] $ \(locale, out) -> do
                outcome <-
                    cwtOnTerminal
                        stage
                        [("LC_ALL", locale)]
                        ( [ "sign"
                          , "bundle.json"
                          , "--signing-key-vault"
                          , "keys/payment.age"
                          ]
                            <> into out
                        )
                        [(prompt, typed)]
                signedInto out allKeep (outcomeResult outcome)
    forM_
        [ (1, "Preprod")
        , (2, "Preview")
        , (7, "a development network (magic 7)")
        ]
        $ \(magic, name) ->
            it ("names " <> name <> ", one transaction and the identity") $
                withSignStage $ \stage -> do
                    tx <- case allKeep of
                        first : _ -> pure first
                        [] -> fail "no transaction"
                    listing stage [tx] magic [addressOn magic strangerKey]
                    writeVaultFrom
                        (stageDir stage </> "one.age")
                        Offline.secretText
                        (identitiesVault [("work", fixedKey)])
                    outcome <-
                        signOnTerminal
                            stage
                            "one.age"
                            ["--vault-identity", "work"]
                            [
                                ( "Sign "
                                    <> shortIdentity tx
                                    <> " on "
                                    <> name
                                    <> " with one.age, identity work"
                                    <> promptEnd
                                , typed
                                )
                            ]
                    signedInto "." [tx] (outcomeResult outcome)
    it "names Mainnet" $
        withSignStage $ \stage -> do
            let key = testKey 1
            _ <-
                bundleWithSigner (stageDir stage) [mainnetAddressOf key]
            writeVaultOf (stageDir stage </> "ours.age") key
            outcome <-
                signOnTerminal
                    stage
                    "ours.age"
                    []
                    [(" on Mainnet with ours.age" <> promptEnd, typed)]
            signedAsShown outcome
    it "replaces control and format characters of the vault's name" $
        withSignStage $ \stage -> do
            let name = "a\ESC[2J\tb.age"
            writeVaultOf (stageDir stage </> name) fixedKey
            outcome <-
                signOnTerminal
                    stage
                    name
                    []
                    [("with a [2J b.age" <> promptEnd, typed)]
            signedInto "." allKeep (outcomeResult outcome)
    it "replaces the characters that reorder or hide, in name and label" $
        withSignStage $ \stage -> do
            -- a right-to-left override and a zero width space
            let name = "a\x202E\&b\x200B.age"
                label = "w\x200Bo\x202Erk"
            writeVaultFrom
                (stageDir stage </> asBytes name)
                Offline.secretText
                (identitiesVault [(label, fixedKey)])
            outcome <-
                cwtOnTerminal
                    stage
                    [("LC_ALL", "C.UTF-8")]
                    ( signArguments name
                        <> ["--vault-identity", label]
                    )
                    [ ("with a b .age, identity w o rk" <> promptEnd, typed)
                    ]
            signedInto "." allKeep (outcomeResult outcome)
  where
    -- the path as its UTF-8 bytes, whatever the locale of the suite: a
    -- byte above ASCII goes through GHC's round trip escape
    asBytes = map escaped . utf8
    escaped c
        | c < '\128' = c
        | otherwise = chr (0xDC00 + ord c)

{- | A terminal run that signed the transactions its view numbers into the
working directory.
-}
signedAsShown :: Outcome Ran -> Expectation
signedAsShown outcome = do
    let numbered =
            [ identity
            | l <- terminalLines (outcomeTerminal outcome)
            , ["transaction", _, "of", _, identity] <- [words l]
            ]
    numbered `shouldSatisfy` (not . null)
    ( ranExit (outcomeResult outcome)
        , ranOut (outcomeResult outcome)
        )
        `shouldBe` (0, printed "." numbered)

-- * The order, on a terminal

onATerminal :: Spec
onATerminal = describe "order-on-a-terminal and refusing-refuses" $ do
    it
        "shows the block, then asks, then announces the key, then signs"
        $ withSignStage
        $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            view <- viewWithNoRecord stage
            recordVaults stage [["fixed.age", fixedOn]]
            identity <- committedIdentity stage
            outcome <-
                onTerminal (stageDir stage) [(promptEnd, typed)] $
                    markingSign stage (Just identity)
            outcomeResult outcome
                `shouldBe` Right
                    [ stageDir stage </> txIdentity tx <> ".witness"
                    | tx <- allKeep
                    ]
            let shown = outcomeTerminal outcome
            claimsNothing fixedOn view (beforeThePrompt shown)
            inOrder
                shown
                [ blockHeader
                , "  signing writes one witness file"
                , promptEnd
                , "cwt: signing with vault "
                , "MARK: a signature"
                ]
            -- nothing is asked before the block, and nothing typed is echoed
            takeWhile (/= blockHeader) (terminalLines shown)
                `shouldSatisfy` (not . any (isInfixOf "passphrase"))
    it
        "refuses another key than the recorded one after the prompt, signing nothing"
        $ withSignStage
        $ \stage -> do
            let vault = stageDir stage </> "fixed.age"
            writeVaultOf vault fixedKey
            listing stage allKeep testnet [strangerOn]
            view <- viewWithNoRecord stage
            recordVaults stage [["fixed.age", fixedOn]]
            writeVaultOf vault strangerKey
            identity <- committedIdentity stage
            outcome <-
                onTerminal (stageDir stage) [(promptEnd, typed)] $
                    markingSign stage (Just identity)
            let shown = outcomeTerminal outcome
            claimsNothing fixedOn view (beforeThePrompt shown)
            outcomeResult outcome
                `shouldBe` Left
                    ( T.pack . drop (length ("cwt: " :: String)) $
                        otherKeyRefusal
                            vault
                            (unnamed fixedOn)
                            (unnamed strangerOn)
                    )
            inOrder shown [blockHeader, promptEnd]
            shown `shouldSatisfy` (not . isInfixOf "MARK")
            witnesses (stageDir stage) `shouldReturn` []
    it "ends on Ctrl-C with no witness and the echo back on" $
        withSignStage $ \stage -> do
            writeVaultOf (stageDir stage </> "fixed.age") fixedKey
            -- Ctrl-C is typed only once the echo is seen off
            outcome <-
                cwtOnWatchedTerminal
                    stage
                    (signArguments "fixed.age")
                    [(promptEnd, ""), (echoIsOff, "\ETX")]
            let ran = outcomeResult outcome
            (ranExit ran, ranOut ran) `shouldBe` (-2, "")
            -- the control: the echo was off while it asked
            ranEchoWasOff ran `shouldBe` True
            ranEchoAfter ran `shouldBe` True
            witnesses (stageDir stage) `shouldReturn` []
            left <- listDirectory (stageDir stage)
            left
                `shouldSatisfy` (not . any (".witness" `isInfixOf`))
  where
    -- what the view of this stage writes when no record says anything
    viewWithNoRecord stage = do
        run <- signOnDescriptor stage "fixed.age" (into "no-record")
        signedIn <- witnesses (stageDir stage </> "no-record")
        length signedIn `shouldBe` 3
        pure $
            takeWhile
                (\l -> l /= blockHeader && not ("cwt: " `isPrefixOf` l))
                (errLines (passRun run))
    beforeThePrompt =
        takeWhile (not . isInfixOf promptEnd) . terminalLines

committedIdentity :: Stage -> IO PackageIdentity
committedIdentity stage = do
    config <- readConfig stage
    case parsePackageIdentity . T.pack <$> (config >>= committedIn) of
        Just (Right identity) -> pure identity
        _ -> fail "the layer is not committed"

{- | Nothing written before the prompt claims what is not yet known: none
of it says that a key signs, and outside the lines of the view, which a
run with no record writes too, the recorded address stands only where it
is called expected or recorded.
-}
claimsNothing :: String -> [String] -> [String] -> Expectation
claimsNothing address view written = do
    view `shouldSatisfy` any (isInfixOf address)
    written `shouldSatisfy` (not . any (isInfixOf "signing with"))
    forM_ (filter (`notElem` view) written) $ \l ->
        when (address `isInfixOf` l) $
            l
                `shouldSatisfy` \said ->
                    "expected" `isInfixOf` said
                        || "recorded" `isInfixOf` said

{- | 'runSignWith' on the stage's vault, asked on the terminal, with a
signer that writes a mark when it signs.
-}
markingSign
    :: Stage
    -> Maybe PackageIdentity
    -> IO (Either Text [FilePath])
markingSign stage committed =
    runSignWith
        marking
        "cwt"
        []
        SignOptions
            { signBundlePath = stageDir stage </> "bundle.json"
            , signWitnessDirectory = Nothing
            , signSigner =
                SignerVault
                    (stageDir stage </> "fixed.age")
                    (PassphraseChoice Nothing Nothing)
                    Nothing
            , signNetworkMagic = Nothing
            , signRules = Nothing
            , signLocalOverlay = Nothing
            , signContext =
                ContextSettings
                    { contextNamed = Nothing
                    , contextDefault = stageLayer stage
                    , contextCommitted = committed
                    , contextConfigFile = stageConfig stage
                    }
            }
  where
    marking key =
        let signer' = signerFromKey key
        in  Signer $ \body -> do
                hPutStrLn stderr "MARK: a signature"
                signTxBody signer' body

bech32 :: String -> ByteString -> String
bech32 prefix bytes =
    case Bech32.humanReadablePartFromText (T.pack prefix) of
        Right hrp ->
            T.unpack $
                Bech32.encodeLenient hrp (Bech32.dataPartFromBytes bytes)
        Left failure -> error (show failure)

-- | The hash of a key, in whatever role an address gives it.
hashOf :: SignKeyDSIGN Ed25519DSIGN -> KeyHash r
hashOf key =
    case rawDeserialiseVerKeyDSIGN (verKeyBytes key) of
        Just verification -> hashKey (VKey verification)
        Nothing -> error "not a verification key"
