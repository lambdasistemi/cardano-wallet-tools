{- |
Module      : Cardano.Wallet.Tools.Wallet.LocalOverlaySpec
Description : A signer's own overlay beside a pinned rule set package
License     : Apache-2.0

The package is the same for every user and pinned by its identity; the
payer is the signer's own. Each requirement of the slice is a group:
the identity does not move, the overlay joins the graph the rules run
over, the view says what is local, the overlay adds only, every payment
key it declares signs, one command writes it, and it uses the names the
package's rules match. The program is run as a process; the key hash, the
address and the entities of an overlay come from the ledger, a bech32
encoder and the graph library's reader, never from the code under test.
-}
module Cardano.Wallet.Tools.Wallet.LocalOverlaySpec (spec) where

import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, sort, tails)
import Data.Text qualified as T
import Support.BeforeSigning (withoutBlock)
import Support.Ledger
import Support.LocalOverlay
import Support.Offline
import Support.RuleRuns
import Support.Rules
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.LocalOverlay: a signer's own overlay beside a pinned package"
        $ do
            identityUnchanged
            joinsGraph
            shown
            addOnly
            payerIsSigner
            overlayWriting
            sameNames

-- | The overlay of the fixed key, as a signer writes it.
honest :: String
honest =
    payerOverlay
        (keyHashBytes fixedKey)
        (addressText (addressOf fixedKey))

-- | A transaction that pays the payer and the application script.
paysPayer :: ConwayTx
paysPayer = atKeyThenScript 1 noDatum

-- | A transaction that pays the application script only.
paysApplication :: ConwayTx
paysApplication = atScript 1 noDatum

-- | The identity with its last digit changed.
otherIdentity :: String -> String
otherIdentity identity =
    init identity <> [if last identity == 'a' then 'b' else 'a']

-- | The text of a run's standard error.
errLines :: Run -> [String]
errLines = lines . runErr

-- * identity-unchanged

identityUnchanged :: Spec
identityUnchanged =
    describe
        "identity-unchanged: the package is pinned and checked as today"
        $ do
            it
                "the rule set line is the package's, whether the local overlay is absent, present or edited"
                $ withStage [paysApplication]
                $ \dir -> do
                    rules <- applicationPackage dir
                    facts <- packageFacts rules
                    local <- writeLocal dir "local.ttl" honest
                    edited <-
                        writeLocal dir "edited.ttl" $
                            alsoDeclaring
                                honest
                                [ ":other a cardano:Entity ;"
                                , "  rdfs:label \"my.script\" ;"
                                , "  cardano:hasIdentifier _:other ."
                                , "_:other a cardano:Identifier ;"
                                , "  cardano:leafType \"PaymentScript\" ;"
                                , "  cardano:bytesHex \"" <> concat (replicate 28 "09") <> "\" ."
                                ]
                    runs <-
                        sequence
                            [ signedWith dir rules (["--out", dir </> name] <> extra)
                            | (name, extra) <-
                                [ ("none", [])
                                , ("local", localArg local)
                                , ("edited", localArg edited)
                                ]
                            ]
                    forM_ runs $ \run -> do
                        runExit run `shouldBe` ExitSuccess
                        take 2 (errLines run)
                            `shouldBe` [ "network: Development network (magic 42)"
                                       , "rule set: " <> unwords (take 3 facts) <> ", identity not pinned"
                                       ]
            it "the pinned identity is accepted beside a local overlay" $
                withStage [paysApplication] $ \dir -> do
                    rules <- applicationPackage dir
                    [_, _, identity, _, _] <- packageFacts rules
                    local <- writeLocal dir "local.ttl" honest
                    run <-
                        signedWith
                            dir
                            rules
                            (["--rules-identity", identity] <> localArg local)
                    runExit run `shouldBe` ExitSuccess
            it
                "another identity is refused beside a local overlay, as it is without"
                $ withStage [paysApplication]
                $ \dir -> do
                    rules <- applicationPackage dir
                    [_, _, identity, _, _] <- packageFacts rules
                    local <- writeLocal dir "local.ttl" honest
                    run <-
                        signedWith
                            dir
                            rules
                            ( ["--rules-identity", otherIdentity identity]
                                <> localArg local
                            )
                    refusedToSign dir run
                    runErr run `shouldSatisfy` isInfixOf "identity mismatch"

-- * local-overlay-joins-graph

joinsGraph :: Spec
joinsGraph =
    describe
        "local-overlay-joins-graph: the rules see the payer the overlay declares"
        $ do
            it "the payment passes with the overlay and is reported without it" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    without <- signedWith dir rules []
                    refusedToSign dir without
                    runErr without
                        `shouldSatisfy` isInfixOf
                            "neither the payer nor the application script"
                    with <- signedWith dir rules (localArg local)
                    signed dir 1 with
            it "an overlay that names another payer does not pass the payment" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <-
                        writeLocal dir "local.ttl" $
                            payerOverlay
                                (keyHashBytes strangerKey)
                                (addressText (addressOf strangerKey))
                    run <- signedWith dir rules (localArg local)
                    refusedToSign dir run
                    runErr run
                        `shouldSatisfy` isInfixOf
                            "neither the payer nor the application script"
            it "the option is a setting: the variable names the file too" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    secret <- passphraseFile dir secretText
                    run <-
                        cwtWith
                            [("CWT_RULES", rules), ("CWT_LOCAL_OVERLAY", local)]
                            secret
                            (["sign", dir </> "bundle.json"] <> vaultArgs dir)
                    signed dir 1 run
            it "an overlay with no rule set package is refused as a command line" $
                withStage [paysPayer] $ \dir -> do
                    local <- writeLocal dir "local.ttl" honest
                    secret <- passphraseFile dir secretText
                    run <-
                        cwtWith
                            []
                            secret
                            (["sign", dir </> "bundle.json"] <> vaultArgs dir <> localArg local)
                    runExit run `shouldBe` ExitFailure 1
                    runErr run `shouldSatisfy` isInfixOf "local-overlay"
                    runErr run `shouldSatisfy` isInfixOf "no rule set package"
                    witnesses dir `shouldReturn` []

-- * local-overlay-shown

shown :: Spec
shown =
    describe "local-overlay-shown: the view says what is local" $ do
        it
            "prints the path and the sha256 of the file, after the rule set line and before the transactions"
            $ withStage [paysPayer]
            $ \dir -> do
                rules <- inertPackage dir
                local <- writeLocal dir "local.ttl" honest
                digest <- sha256Hex <$> BS.readFile local
                run <- signedWith dir rules (localArg local)
                runExit run `shouldBe` ExitSuccess
                case dropWhile (not . ("rule set: " `isPrefixOf`)) (errLines run) of
                    _ : layer : second : _ -> do
                        layer `shouldBe` "context: none in use"
                        second
                            `shouldBe` ("local overlay: " <> local <> " sha256:" <> digest)
                    other -> expectationFailure ("no rule set line: " <> show other)
                errLines run
                    `shouldSatisfy` (\ls -> length (filter ("local overlay: " `isPrefixOf`) ls) == 1)
        it
            "is printed before any passphrase: with a passphrase that is never given, the whole view is out, byte for byte, and the program waits"
            $ withStage [paysPayer]
            $ \dir -> do
                rules <- inertPackage dir
                local <- writeLocal dir "local.ttl" honest
                digest <- sha256Hex <$> BS.readFile local
                exe <- cwtBinary
                (printed, waiting) <-
                    viewBeforePassphrase
                        dir
                        exe
                        [("CWT_RULES", rules)]
                        ( ["sign", dir </> "bundle.json"]
                            <> vaultArgs dir
                            <> localArg local
                        )
                waiting `shouldBe` True
                expected <- wholeView
                withoutBlock (normalisedRaw dir digest printed)
                    `shouldReturn` expected
        forM_
            [ ("after it reads the passphrase", Late)
            , ("without its newline before it reads the passphrase", Unterminated)
            ]
            $ \(when_, lastRow) ->
                it
                    ( "the order check refuses a program that prints the last row of the view "
                        <> when_
                    )
                    $ withStage [paysPayer]
                    $ \dir -> do
                        expected <- wholeView
                        file <- stagedView dir expected
                        script <- readsPassphraseAfter dir lastRow
                        (printed, waiting) <-
                            viewBeforePassphrase dir "sh" [] [script, file]
                        waiting `shouldBe` True
                        printed `shouldNotBe` expected
        it
            "the order check accepts a program that prints the whole view, newline included, before it reads the passphrase"
            $ withStage [paysPayer]
            $ \dir -> do
                expected <- wholeView
                file <- stagedView dir expected
                script <- readsPassphraseAfter dir Whole
                (printed, waiting) <-
                    viewBeforePassphrase dir "sh" [] [script, file]
                waiting `shouldBe` True
                printed `shouldBe` expected
        it
            "the view with the option is the committed golden, every local name marked"
            $ withStage [paysPayer]
            $ \dir -> do
                rules <- inertPackage dir
                local <- writeLocal dir "local.ttl" honest
                digest <- sha256Hex <$> BS.readFile local
                run <-
                    signedWith dir rules (["--out", dir </> "out"] <> localArg local)
                runExit run `shouldBe` ExitSuccess
                expected <- golden "view-with-local.golden.txt"
                withoutBlock (normalised dir digest (runErr run))
                    `shouldReturn` expected
        it "the view without the option is the committed golden, unchanged" $
            withStage [paysPayer] $ \dir -> do
                rules <- inertPackage dir
                run <- signedWith dir rules ["--out", dir </> "out"]
                runExit run `shouldBe` ExitSuccess
                expected <- golden "view-without-local.golden.txt"
                withoutBlock (normalised dir "" (runErr run))
                    `shouldReturn` expected
                -- the names line says the words; no other line does
                let namesLine =
                        "names: from the rule set package, or from your local overlay when marked [mine]; unnamed: neither names it"
                unlines (filter (/= namesLine) (lines (runErr run)))
                    `shouldNotSatisfy` isInfixOf "local overlay"
                runErr run `shouldNotSatisfy` isInfixOf localMark
        it "a name of the local overlay is marked where the view shows it" $
            withStage [paysPayer] $ \dir -> do
                rules <- inertPackage dir
                local <-
                    writeLocal dir "local.ttl" $
                        overlayFor "signer.payer" "PaymentKey" (keyHashBytes fixedKey)
                run <-
                    signedWith dir rules (["--out", dir </> "out"] <> localArg local)
                runExit run `shouldBe` ExitSuccess
                runErr run
                    `shouldSatisfy` isInfixOf ("(signer.payer" <> localMark <> ")")
                -- a row a person reads marks it [mine]
                runErr run `shouldSatisfy` isInfixOf "(signer.payer [mine])"
        it "a name of the package is not marked" $
            withStage [paysPayer] $ \dir -> do
                rules <- inertPackage dir
                local <- writeLocal dir "local.ttl" honest
                run <-
                    signedWith dir rules (["--out", dir </> "out"] <> localArg local)
                runErr run `shouldSatisfy` isInfixOf "ckeri.application"
                runErr run
                    `shouldNotSatisfy` isInfixOf ("ckeri.application" <> localMark)

-- * add-only

addOnly :: Spec
addOnly =
    describe
        "add-only: a local overlay never redefines a term of the package"
        $ do
            it "accepts the valid overlay" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    local <- writeLocal dir "local.ttl" honest
                    run <- signedWith dir rules (localArg local)
                    signed dir 1 run
            forM_ redefinitions $ \(name, subject, offending, statements) ->
                it ("refuses " <> name <> ", naming the whole statement and the file") $
                    withStage [paysPayer] $ \dir -> do
                        rules <- applicationPackage dir
                        local <-
                            writeLocal dir "local.ttl" (alsoDeclaring honest statements)
                        run <- signedWith dir rules (localArg local)
                        refusedToSign dir run
                        runErr run `shouldSatisfy` isInfixOf local
                        runErr run `shouldSatisfy` isInfixOf addOnlyRefusal
                        -- one line says subject, predicate and object, in that order
                        let refusals = filter (isInfixOf addOnlyRefusal) (errLines run)
                            names line =
                                any
                                    ( \(predicate, object) ->
                                        inOrder [subject, predicate, object] line
                                    )
                                    offending
                        refusals `shouldSatisfy` any names
            it
                "names the statement that is offending: two statements on one term give two refusals"
                $ forM_ [("alpha", "beta"), ("beta", "alpha")]
                $ \(named, other) ->
                    withStage [paysPayer] $ \dir -> do
                        rules <- applicationPackage dir
                        local <-
                            writeLocal dir "local.ttl" $
                                alsoDeclaring
                                    honest
                                    [ "<urn:ckeri:overlay#ckeri_application> rdfs:label \""
                                        <> named
                                        <> "\" ."
                                    ]
                        run <- signedWith dir rules (localArg local)
                        refusedToSign dir run
                        runErr run `shouldSatisfy` isInfixOf ("\"" <> named <> "\"")
                        runErr run `shouldNotSatisfy` isInfixOf ("\"" <> other <> "\"")
  where
    label = "http://www.w3.org/2000/01/rdf-schema#label"
    rdfTypeIri = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
    vocab =
        ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
        )
    application = "urn:ckeri:overlay#ckeri_application"
    applicationScript = concat (replicate 28 "07")
    -- name, the term, the statements about it that the file holds as the
    -- predicate and object a refusal may name, and the text added to the file
    redefinitions =
        [
            ( "a label on an entity of the package overlay"
            , application
            , [(label, "signer.payer")]
            , ["<" <> application <> "> rdfs:label \"signer.payer\" ."]
            )
        ,
            ( "a new type for an entity of the package overlay"
            , application
            , [(rdfTypeIri, vocab "Transaction")]
            , ["<" <> application <> "> a cardano:Transaction ."]
            )
        ,
            ( "a statement about the identifier of the application script"
            , "urn:cardano:id:PaymentScript:" <> applicationScript
            ,
                [ (rdfTypeIri, vocab "Identifier")
                , (vocab "leafType", "PaymentScript")
                , (vocab "bytesHex", applicationScript)
                ]
            ,
                [ ":mine a cardano:Entity ;"
                , "  rdfs:label \"signer.payer\" ;"
                , "  cardano:hasIdentifier _:mine ."
                , "_:mine a cardano:Identifier ;"
                , "  cardano:leafType \"PaymentScript\" ;"
                , "  cardano:bytesHex \"" <> applicationScript <> "\" ."
                ]
            )
        ,
            ( "a statement about a term of the vocabulary"
            , vocab "Entity"
            , [(label, "payer")]
            , ["cardano:Entity rdfs:label \"payer\" ."]
            )
        ,
            ( "a statement about a shape of a rule"
            , "urn:ckeri:rule#NothingButPayments"
            , [("http://www.w3.org/ns/shacl#deactivated", "true")]
            ,
                [ "<urn:ckeri:rule#NothingButPayments> <http://www.w3.org/ns/shacl#deactivated> true ."
                ]
            )
        ,
            ( "an entity of the package overlay retyped as an identifier, which is also malformed"
            , application
            , [(rdfTypeIri, vocab "Identifier")]
            , ["<" <> application <> "> a cardano:Identifier ."]
            )
        ,
            ( "a shape of a rule retyped as an identifier, which is also malformed"
            , "urn:ckeri:rule#NothingButPayments"
            , [(rdfTypeIri, vocab "Identifier")]
            , ["<urn:ckeri:rule#NothingButPayments> a cardano:Identifier ."]
            )
        ,
            ( "a term of the vocabulary retyped as an identifier, which is also malformed"
            , vocab "Entity"
            , [(rdfTypeIri, vocab "Identifier")]
            , ["cardano:Entity a cardano:Identifier ."]
            )
        ]

-- | Whether the pieces occur in the text in that order.
inOrder :: [String] -> String -> Bool
inOrder [] _ = True
inOrder (piece : more) text =
    case [rest | rest <- tails text, piece `isPrefixOf` rest] of
        rest : _ -> inOrder more (drop (length piece) rest)
        [] -> False

-- * payer-is-signer

payerIsSigner :: Spec
payerIsSigner =
    describe
        "payer-is-signer: every payment key the overlay declares signs"
        $ do
            forM_ signers $ \(how, signerArgs) -> do
                it ("accepts the overlay written for the key, " <> how) $
                    withStage [paysApplication] $ \dir -> do
                        rules <- applicationPackage dir
                        local <- writeLocal dir "local.ttl" honest
                        run <-
                            signWith [("CWT_RULES", rules)] dir (signerArgs dir) (localArg local)
                        signed dir 1 run
                it ("refuses a changed key hash for that reason alone, " <> how) $
                    withStage [paysApplication] $ \dir -> do
                        rules <- applicationPackage dir
                        let text = withHexChanged (keyHashBytes fixedKey) honest
                            changed = changedHex
                        local <- writeLocal dir "local.ttl" text
                        run <-
                            signWith [("CWT_RULES", rules)] dir (signerArgs dir) (localArg local)
                        refusedToSign dir run
                        runErr run `shouldSatisfy` isInfixOf changed
                        runErr run `shouldSatisfy` isInfixOf payerRefusal
                        runErr run `shouldSatisfy` isInfixOf local
                        -- nothing else refused it: the rules passed and the view was shown
                        -- a key file is refused before the view, a vault's
                        -- key after it
                        isInfixOf "transaction 1 of 1" (runErr run)
                            `shouldBe` (how == "with the vault")
                        runErr run `shouldNotSatisfy` isInfixOf addOnlyRefusal
                        runErr run `shouldNotSatisfy` isInfixOf "neither the payer"
                it
                    ( "refuses an overlay that declares another key beside the signer's, "
                        <> how
                    )
                    $ withStage [paysApplication]
                    $ \dir -> do
                        rules <- applicationPackage dir
                        local <-
                            writeLocal dir "local.ttl" $
                                overlayFor "second.payer" "PaymentKey" (keyHashBytes strangerKey)
                                    <> honestBody
                        run <-
                            signWith [("CWT_RULES", rules)] dir (signerArgs dir) (localArg local)
                        refusedToSign dir run
                        runErr run
                            `shouldSatisfy` isInfixOf (hexOf (keyHashBytes strangerKey))
                        runErr run `shouldSatisfy` isInfixOf payerRefusal
                forM_ declarationForms $ \(form, statementsFor) -> do
                    it
                        ( "refuses a payment key of another signer declared by "
                            <> form
                            <> ", "
                            <> how
                        )
                        $ withStage [paysApplication]
                        $ \dir -> do
                            rules <- applicationPackage dir
                            let stranger = hexOf (keyHashBytes strangerKey)
                            local <-
                                writeLocal dir "local.ttl" $
                                    alsoDeclaring honest (statementsFor stranger)
                            run <-
                                signWith [("CWT_RULES", rules)] dir (signerArgs dir) (localArg local)
                            refusedToSign dir run
                            runErr run `shouldSatisfy` isInfixOf payerRefusal
                            runErr run `shouldSatisfy` isInfixOf stranger
                            runErr run `shouldSatisfy` isInfixOf local
                    it
                        ( "accepts the key of the signer declared by "
                            <> form
                            <> ", "
                            <> how
                        )
                        $ withStage [paysApplication]
                        $ \dir -> do
                            rules <- applicationPackage dir
                            local <-
                                writeLocal dir "local.ttl" $
                                    alsoDeclaring
                                        honest
                                        (statementsFor (hexOf (keyHashBytes fixedKey)))
                            run <-
                                signWith [("CWT_RULES", rules)] dir (signerArgs dir) (localArg local)
                            signed dir 1 run
  where
    signers =
        [ ("with the vault", vaultArgs)
        , ("with a key file", keyFileArgs)
        ]
    -- the ways a payment key is declared, as the statements to add to an
    -- overlay, given the hex of the key
    declarationForms =
        [
            ( "a named node typed as an identifier"
            , \hex ->
                [ "<urn:signer:key#named> a cardano:Entity ;"
                , "  rdfs:label \"named.payer\" ;"
                , "  cardano:hasIdentifier <urn:signer:key#node> ."
                , "<urn:signer:key#node> a cardano:Identifier ;"
                , "  cardano:leafType \"PaymentKey\" ;"
                , "  cardano:bytesHex \"" <> hex <> "\" ."
                ]
            )
        ,
            ( "a named node that is not typed as an identifier"
            , \hex ->
                [ "<urn:signer:key#named> a cardano:Entity ;"
                , "  rdfs:label \"named.payer\" ;"
                , "  cardano:hasIdentifier <urn:signer:key#node> ."
                , "<urn:signer:key#node> cardano:leafType \"PaymentKey\" ;"
                , "  cardano:bytesHex \"" <> hex <> "\" ."
                ]
            )
        ,
            ( "a blank node that is not typed as an identifier"
            , \hex ->
                [ "<urn:signer:key#named> a cardano:Entity ;"
                , "  rdfs:label \"blank.payer\" ;"
                , "  cardano:hasIdentifier [ cardano:leafType \"PaymentKey\" ;"
                , "    cardano:bytesHex \"" <> hex <> "\" ] ."
                ]
            )
        ,
            ( "the canonical identifier IRI named by an entity, with no node of its own"
            , \hex ->
                [ "<urn:signer:key#named> a cardano:Entity ;"
                , "  rdfs:label \"canonical.payer\" ;"
                , "  cardano:hasIdentifier <urn:cardano:id:PaymentKey:" <> hex <> "> ."
                ]
            )
        ,
            ( "a node of that leaf type that no entity names"
            , \hex ->
                [ "<urn:signer:key#loose> cardano:leafType \"PaymentKey\" ;"
                , "  cardano:bytesHex \"" <> hex <> "\" ."
                ]
            )
        ]
    changedHex =
        let hex = hexOf (keyHashBytes fixedKey)
        in  init hex <> [if last hex == '0' then '1' else '0']
    -- the entities of 'honest' without its prefixes
    honestBody = unlines (drop 3 (lines honest))

-- * overlay-command

overlayWriting :: Spec
overlayWriting =
    describe
        "overlay-command: cwt local-overlay writes the overlay from the signer's key"
        $ do
            it
                "has a one-screen help of its own that says what it is for and what it takes"
                $ do
                    run <- viaCwt ["local-overlay", "--help"] ""
                    runExit run `shouldBe` ExitSuccess
                    runErr run `shouldBe` ""
                    case lines (runOut run) of
                        usage : _ -> usage `shouldSatisfy` isPrefixOf "Usage: cwt local-overlay"
                        [] -> expectationFailure "the help is empty"
                    forM_
                        [ "--local-overlay"
                        , "--signing-key FILE"
                        , "--signing-key-vault FILE"
                        , "--network-magic N"
                        ]
                        $ \piece -> runOut run `shouldSatisfy` isInfixOf piece
                    address <- viaCwt ["address", "--help"] ""
                    forM_ [run, address] $ \page ->
                        length (lines (runOut page)) `shouldSatisfy` (<= 24)
            forM_ [42, 1, 764824073] $ \network ->
                it
                    ( "writes the payer and the address of the key on network "
                        <> show network
                    )
                    $ withStage [paysApplication]
                    $ \dir -> do
                        run <- overlayCommand dir (keyFile dir <> magicArgs network)
                        runExit run `shouldBe` ExitSuccess
                        runErr run `shouldBe` ""
                        entities <-
                            entitiesOf (BS.pack (map (fromIntegral . fromEnum) (runOut run)))
                        address <- viaCwt (["address"] <> keyFile dir <> magicArgs network) ""
                        runExit address `shouldBe` ExitSuccess
                        let addressLabel =
                                T.strip (T.pack (runOut address))
                            expectedLabel = expectedAddress network (verKeyBytes fixedKey)
                            hash = T.pack (hexOf (keyHashBytes fixedKey))
                        addressLabel `shouldBe` expectedLabel
                        sort entities
                            `shouldBe` sort
                                [ Entity "signer.payer" [("PaymentKey", hash)]
                                , Entity expectedLabel [("PaymentKey", hash)]
                                ]
            it "writes the same overlay for the vault as for the key file" $
                withStage [paysApplication] $ \dir -> do
                    fromKey <- overlayCommand dir (keyFile dir <> magicArgs 42)
                    fromVault <-
                        overlayCommand
                            dir
                            ( [ "--signing-key-vault"
                              , dir </> "fixed.age"
                              , "--passphrase-fd"
                              , "3"
                              ]
                                <> magicArgs 42
                            )
                    runExit fromVault `shouldBe` ExitSuccess
                    runOut fromVault `shouldBe` runOut fromKey
            it "is accepted by sign for that key" $
                withStage [paysPayer] $ \dir -> do
                    rules <- applicationPackage dir
                    written <- overlayCommand dir (keyFile dir <> magicArgs 42)
                    runExit written `shouldBe` ExitSuccess
                    local <- writeLocal dir "local.ttl" (runOut written)
                    run <- signedWith dir rules (localArg local)
                    signed dir 1 run
            it "writes an overlay another key's signing refuses" $
                withStage [paysApplication] $ \dir -> do
                    rules <- applicationPackage dir
                    BS.writeFile (dir </> "stranger.skey") (skeyEnvelope strangerKey)
                    written <-
                        overlayCommand
                            dir
                            (["--signing-key", dir </> "stranger.skey"] <> magicArgs 42)
                    runExit written `shouldBe` ExitSuccess
                    local <- writeLocal dir "local.ttl" (runOut written)
                    run <- signedWith dir rules (localArg local)
                    refusedToSign dir run
                    runErr run `shouldSatisfy` isInfixOf payerRefusal
  where
    keyFile dir = ["--signing-key", dir </> "fixed.skey"]

-- * same-names-as-package-overlay

sameNames :: Spec
sameNames =
    describe
        "same-names-as-package-overlay: the labels and the identifier form the package's rules match"
        $ do
            it
                "uses the labels, the leaf type and the statements of the registry's package overlay"
                $ withStage [paysApplication]
                $ \dir -> do
                    registry <- BS.readFile registryOverlayFixture >>= entitiesOf
                    registryPredicates <-
                        BS.readFile registryOverlayFixture >>= predicatesOf
                    let payerEntities =
                            [ e
                            | e <- registry
                            , ("PaymentKey", _) : _ <- [entityIdentifiers e]
                            ]
                        labelOfPayer =
                            [ entityLabel e
                            | e <- payerEntities
                            , not ("addr" `T.isPrefixOf` entityLabel e)
                            ]
                    labelOfPayer `shouldBe` ["signer.payer"]
                    run <-
                        overlayCommand
                            dir
                            (["--signing-key", dir </> "fixed.skey"] <> magicArgs 42)
                    runExit run `shouldBe` ExitSuccess
                    let bytes = BS.pack (map (fromIntegral . fromEnum) (runOut run))
                    written <- entitiesOf bytes
                    writtenPredicates <- predicatesOf bytes
                    map entityLabel written `shouldSatisfy` elem "signer.payer"
                    -- the same kind of identifier, over the same statements
                    forM_ written $ \e ->
                        map fst (entityIdentifiers e)
                            `shouldBe` ["PaymentKey"]
                    length written `shouldBe` length payerEntities
                    writtenPredicates `shouldBe` registryPredicates

{- | The whole view of the paying transaction, as the golden has it, without
the line that says which key signs: that line comes after the passphrase.
-}
wholeView :: IO String
wholeView =
    unlines
        . filter (not . ("cwt: signing with" `isPrefixOf`))
        . lines
        <$> golden "view-with-local.golden.txt"

-- | A file the stand-in programs print the lines of.
stagedView :: FilePath -> String -> IO FilePath
stagedView dir view = do
    let file = dir </> "view.txt"
    writeFile file view
    pure file
