{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.SignTxKeyGuardSpec
Description : sign-tx signs only with the key the operator meant
License     : Apache-2.0

@sign-tx@ reads one transaction and nothing else, so the only role it can
prove for the key it opened is that the key's hash is among the body's
required signers. Every example runs the program as a process, with a
key the spec made itself and a transaction the ledger built, and reads
the outcome from the process: the status, the two streams, and the
witness the ledger finds in what came out. The hashes and the witness
are obtained from the key by the hashing and signing primitives, never
from the program under test.
-}
module Cardano.Wallet.Tools.Wallet.SignTxKeyGuardSpec (spec) where

import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (eraProtVerHigh)
import Cardano.Wallet.Tools.Sign (DetachedWitness (..))
import Cardano.Wallet.Tools.Wallet.Command.SignTx
    ( SignTxDecision (..)
    , decideSignTx
    )
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Char (toUpper)
import Data.List (elemIndex, isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Word (Word8)
import Support.Ledger
    ( bodyBytesOf
    , hexOf
    , keyHashBytes
    , runtimeKey
    , txFromCbor
    , verKeyBytes
    , witnessesIn
    )
import Support.SignView (plainTx, withRequiredSigners)
import Support.Vault
    ( bodyHash
    , fixturePath
    , keyHashOf
    , publicOf
    , readHexFixture
    , seedEnvelope
    , seedKey
    , signatureVerifies
    , verificationKeyOfFixture
    , withTempDir
    )
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , elements
    , forAll
    , listOf
    , property
    , (==>)
    )

-- | Where the key a run opens is kept.
data Source = Plain | Vault
    deriving stock (Eq, Show, Enum, Bounded)

-- | A key made by the spec, and the command line words that open it.
data Held = Held
    { heldWords :: [String]
    , heldDescriptor :: FilePath
    }

-- | What the transaction says about the key under test.
data Role
    = -- | the key is a required signer
      Required
    | -- | the transaction requires no signer at all
      NoSigners
    | -- | the transaction requires a signer that is another key
      OtherSigner
    deriving stock (Eq, Show, Enum, Bounded)

-- | What the expected key hash of a command line is.
data Expecting = Own | Another
    deriving stock (Eq, Show)

data Outcome = Refused | Signed | SignedWithNotice
    deriving stock (Eq, Show)

-- | One line of the decision table, for one choice of its columns.
data Row = Row
    { rowNumber :: Int
    , rowExpecting :: Maybe Expecting
    , rowRole :: Role
    , rowAllow :: Bool
    , rowOutcome :: Outcome
    }
    deriving stock (Show)

-- | The decision table, every row for every role that it covers.
table :: [Row]
table =
    [ Row 1 (Just Another) role allow Refused
    | role <- [minBound .. maxBound]
    , allow <- [False, True]
    ]
        <> [Row 2 (Just Own) Required allow Signed | allow <- [False, True]]
        <> [ Row 3 (Just Own) role False Refused
           | role <- [NoSigners, OtherSigner]
           ]
        <> [ Row 4 (Just Own) role True SignedWithNotice
           | role <- [NoSigners, OtherSigner]
           ]
        <> [Row 5 Nothing Required allow Signed | allow <- [False, True]]
        <> [ Row 6 Nothing role False Refused
           | role <- [NoSigners, OtherSigner]
           ]
        <> [ Row 7 Nothing role True SignedWithNotice
           | role <- [NoSigners, OtherSigner]
           ]

rowsNumbered :: [Int] -> [Row]
rowsNumbered numbers = filter ((`elem` numbers) . rowNumber) table

label :: Row -> String
label row =
    "row "
        <> show (rowNumber row)
        <> ": "
        <> maybe
            "no expected hash"
            (\e -> "expected hash is " <> expecting e)
            (rowExpecting row)
        <> ", "
        <> case rowRole row of
            Required -> "the key is a required signer"
            NoSigners -> "the transaction requires no signer"
            OtherSigner -> "the transaction requires another key"
        <> (if rowAllow row then ", --allow-unlisted-key" else "")
  where
    expecting = \case
        Own -> "the key's"
        Another -> "another key's"

-- * The keys and the transactions

-- | The key under test, and the other key.
mine, other :: Word8
mine = 1
other = 2

-- | The key hash of a seed, as the hashing primitive gives it, in hex.
hashHex :: Word8 -> String
hashHex = hexOf . keyHashBytes . runtimeKey

-- | An unsigned transaction requiring the keys of the seeds given, in hex.
txRequiring :: [Word8] -> String
txRequiring seeds =
    hexOf . serialize' (eraProtVerHigh @ConwayEra) $
        withRequiredSigners (keyHashBytes . runtimeKey <$> seeds) plainTx

txFor :: Role -> String
txFor = \case
    Required -> txRequiring [mine]
    NoSigners -> txRequiring []
    OtherSigner -> txRequiring [other]

-- | The words that give the expected hash of a row.
expectedWords :: Maybe Expecting -> [String]
expectedWords = \case
    Nothing -> []
    Just Own -> ["--expected-key-hash", hashHex mine]
    Just Another -> ["--expected-key-hash", hashHex other]

allowWords :: Bool -> [String]
allowWords allow = ["--allow-unlisted-key" | allow]

-- | A key of the spec, held in a file or sealed in a vault, in a scratch directory.
withHeld :: Source -> Word8 -> (FilePath -> Held -> IO a) -> IO a
withHeld source seed action = withTempDir "key-guard" $ \dir -> do
    let keyFile = dir </> "key.skey"
        secret = dir </> "passphrase"
        vault = dir </> "key.age"
    BS.writeFile keyFile (seedEnvelope (seedKey seed))
    BS.writeFile secret "guard passphrase\n"
    case source of
        Plain ->
            action dir (Held ["--signing-key", keyFile] "/dev/null")
        Vault -> do
            sealed <-
                invokeWith
                    Cwt
                    secret
                    [ "seal"
                    , "--signing-key"
                    , keyFile
                    , "--out"
                    , vault
                    , "--passphrase-fd"
                    , "3"
                    , "--work-factor"
                    , "10"
                    ]
                    ""
            runExit sealed `shouldBe` ExitSuccess
            action
                dir
                ( Held
                    ["--signing-key-vault", vault, "--passphrase-fd", "3"]
                    secret
                )

-- | @sign-tx@ of a program, with the key held and more words, on a transaction.
signTx :: Program -> Held -> [String] -> String -> IO Run
signTx program held more =
    invokeWith
        program
        (heldDescriptor held)
        (via program <> ["sign-tx"] <> heldWords held <> more)

via :: Program -> [String]
via = \case
    Cwt -> []
    Host -> ["wallet"]

-- | What a program said, in the words of @cwt@.
inCwtWords :: Program -> Run -> Run
inCwtWords program run = case program of
    Cwt -> run
    Host -> run{runErr = asCwt (runErr run), runOut = asCwt (runOut run)}

-- * What an outcome is

announcements :: Run -> [String]
announcements = filter ("signing with" `isInfixOf`) . lines . runErr

{- | The transaction that came out is the one that went in, with one
witness of the key under test, whose signature verifies over the hash
of the body.
-}
assertSignedBy :: Word8 -> String -> Run -> IO ()
assertSignedBy seed txHex run = do
    runExit run `shouldBe` ExitSuccess
    came <- decodeHex (runOut run)
    went <- decodeHex txHex
    bodyBytesOf (txFromCbor came) `shouldBe` bodyBytesOf (txFromCbor went)
    let vkey = verKeyBytes (runtimeKey seed)
    case witnessesIn (txFromCbor came) of
        [witness] -> do
            detachedWitnessVKey witness `shouldBe` vkey
            detachedWitnessSignature witness
                `shouldSatisfy` signatureVerifies
                    vkey
                    (bodyHash (bodyBytesOf (txFromCbor went)))
        witnesses ->
            expectationFailure
                ("one witness expected, found " <> show (length witnesses))
  where
    decodeHex text =
        either fail pure (B16.decode (BC.pack (filter (/= '\n') text)))

{- | A refusal as the table has it: status 21, nothing on standard
output, one line on standard error that names the key, the reasons it
gives, and does not say that anything was signed.
-}
assertRefused :: [String] -> Run -> IO ()
assertRefused named run = do
    runExit run `shouldBe` ExitFailure 21
    runOut run `shouldBe` ""
    length (lines (runErr run)) `shouldBe` 1
    announcements run `shouldBe` []
    forM_ (hashHex mine : named) $ \word ->
        runErr run `shouldSatisfy` isInfixOf word

-- | What a refusal of this row names.
reasonOf :: Row -> [String]
reasonOf row = case (rowExpecting row, rowRole row) of
    (Just Another, _) -> [hashHex other]
    _ -> ["not a required signer", "--allow-unlisted-key"]

-- | A line of the table holds, for a program, on a key source.
assertRow :: Program -> Source -> Row -> IO ()
assertRow program source row =
    withHeld source mine $ \_ held -> do
        let tx = txFor (rowRole row)
        run <-
            inCwtWords program
                <$> signTx
                    program
                    held
                    (expectedWords (rowExpecting row) <> allowWords (rowAllow row))
                    tx
        case rowOutcome row of
            Refused -> assertRefused (reasonOf row) run
            Signed -> do
                assertSignedBy mine tx run
                length (lines (runErr run)) `shouldBe` 1
                length (announcements run) `shouldBe` 1
            SignedWithNotice -> do
                assertSignedBy mine tx run
                length (announcements run) `shouldBe` 1
                let notices = filter (not . ("signing with" `isInfixOf`)) (lines (runErr run))
                length notices `shouldBe` 1
                forM_ notices $ \notice -> do
                    notice `shouldSatisfy` isInfixOf "not a required signer"
                    notice `shouldSatisfy` isInfixOf "--allow-unlisted-key"

forEachSource :: (Source -> Spec) -> Spec
forEachSource each = forM_ [minBound .. maxBound] $ \source ->
    describe (show source <> " key") (each source)

rowExamples :: Program -> [Int] -> Spec
rowExamples program numbers = forEachSource $ \source ->
    forM_ (rowsNumbered numbers) $ \row ->
        it (label row) (assertRow program source row)

spec :: Spec
spec = describe "sign-tx key guard" $ do
    describe "expected key hash mismatch" $ do
        mismatchProperty
        rowExamples Cwt [1]
        decisionExamples [1]
        forEachSource $ \source -> do
            it
                "refuses a key that is a required signer when another hash is expected"
                $ withHeld source mine
                $ \_ held -> do
                    let tx = txRequiring [mine, other]
                    run <- signTx Cwt held ["--expected-key-hash", hashHex other] tx
                    assertRefused [hashHex other] run
            it
                "refuses an expected hash given in capitals as it refuses it in lower case"
                $ withHeld source mine
                $ \_ held -> do
                    let tx = txRequiring [mine]
                    run <-
                        signTx
                            Cwt
                            held
                            ["--expected-key-hash", map toUpper (hashHex other)]
                            tx
                    runExit run `shouldBe` ExitFailure 21
                    runOut run `shouldBe` ""
            it
                "signs when the expected hash is the key's, the control of the refusals"
                $ withHeld source mine
                $ \_ held -> do
                    let tx = txRequiring [mine]
                    run <- signTx Cwt held ["--expected-key-hash", hashHex mine] tx
                    assertSignedBy mine tx run
    describe "unproven role" $ do
        rowExamples Cwt [3, 6]
        decisionExamples [3, 6]
        forEachSource $ \source ->
            it "signs the same key once the transaction lists it, the control" $
                withHeld source mine $ \_ held -> do
                    forM_ [[mine], [mine, other]] $ \listed -> do
                        let tx = txRequiring listed
                        plain <- signTx Cwt held [] tx
                        assertSignedBy mine tx plain
                        named <- signTx Cwt held ["--expected-key-hash", hashHex mine] tx
                        assertSignedBy mine tx named
    describe "required signer" $ do
        rowExamples Cwt [2, 5]
        decisionExamples [2, 5]
        it
            "writes the committed signed transaction for the golden key, with or without its hash"
            $ do
                unsigned <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
                expected <- readHexFixture "golden/signed.expected.cbor.hex"
                secret <- verificationKeyOfFixture "golden/payment.skey"
                let flags = ["--expected-key-hash", hexOf (keyHashOf (publicOf secret))]
                    key = ["--signing-key", fixturePath "golden/payment.skey"]
                forM_ [[], flags] $ \more -> do
                    run <- viaCwt (["sign-tx"] <> key <> more) unsigned
                    runExit run `shouldBe` ExitSuccess
                    runOut run `shouldBe` BC.unpack (B16.encode expected)
                    length (lines (runErr run)) `shouldBe` 1
        it
            "writes the committed signed transaction for the golden key in a vault"
            $ do
                unsigned <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
                expected <- readHexFixture "golden/signed.expected.cbor.hex"
                secret <- verificationKeyOfFixture "golden/payment.skey"
                forM_
                    [[], ["--expected-key-hash", hexOf (keyHashOf (publicOf secret))]]
                    $ \more -> do
                        run <-
                            invokeWith
                                Cwt
                                (fixturePath "golden/passphrase")
                                ( ["sign-tx", "--signing-key-vault"]
                                    <> [fixturePath "golden/cli.vault.age", "--passphrase-fd", "3"]
                                    <> more
                                )
                                unsigned
                        runExit run `shouldBe` ExitSuccess
                        runOut run `shouldBe` BC.unpack (B16.encode expected)
        it "takes the hash of an extended key from its verification key" $ do
            own <- readFile "test/fixtures/vault/golden/xsk-unsigned.cbor.hex"
            foreign' <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
            let vault =
                    [ "sign-tx"
                    , "--signing-key-vault"
                    , fixturePath "golden/xsk.vault.age"
                    , "--passphrase-fd"
                    , "3"
                    ]
                secret = fixturePath "golden/passphrase"
            signed <- invokeWith Cwt secret vault own
            runExit signed `shouldBe` ExitSuccess
            -- the key that signed is a required signer of what it signed: its
            -- hash, from the hashing primitive, is in the transaction's bytes
            case witnessesIn
                ( txFromCbor
                    ( either
                        error
                        id
                        (B16.decode (BC.pack (filter (/= '\n') (runOut signed))))
                    )
                ) of
                [witness] ->
                    own
                        `shouldSatisfy` isInfixOf
                            (hexOf (keyHashOf (detachedWitnessVKey witness)))
                witnesses ->
                    expectationFailure
                        ("one witness expected, found " <> show (length witnesses))
            refused <- invokeWith Cwt secret vault foreign'
            runExit refused `shouldBe` ExitFailure 21
            runOut refused `shouldBe` ""
    describe "allow unlisted key" $ do
        acknowledgementProperty
        rowExamples Cwt [4, 7]
        decisionExamples [4, 7]
        forEachSource $ \source ->
            it
                "signs only once the flag is given: the same run without it is refused"
                $ withHeld source mine
                $ \_ held -> do
                    forM_ [NoSigners, OtherSigner] $ \role -> do
                        let tx = txFor role
                        without <- signTx Cwt held [] tx
                        runExit without `shouldBe` ExitFailure 21
                        with <- signTx Cwt held ["--allow-unlisted-key"] tx
                        assertSignedBy mine tx with
        forEachSource $ \source ->
            it "does not say a required signer was unlisted" $
                withHeld source mine $ \_ held -> do
                    let tx = txRequiring [mine]
                    run <- signTx Cwt held ["--allow-unlisted-key"] tx
                    assertSignedBy mine tx run
                    runErr run `shouldNotSatisfy` isInfixOf "not a required signer"
    describe "refusal" $ do
        rowExamples Cwt [1, 3, 6]
        decisionExamples [1, 3, 6]
        forEachSource $ \source ->
            it "leaves nothing on standard output, whatever the transaction" $
                withHeld source mine $ \_ held ->
                    forM_ [NoSigners, OtherSigner, Required] $ \role -> do
                        run <-
                            signTx Cwt held ["--expected-key-hash", hashHex other] (txFor role)
                        runExit run `shouldBe` ExitFailure 21
                        runOut run `shouldBe` ""
                        length (lines (runErr run)) `shouldBe` 1
    describe "announcement" $ do
        forEachSource $ \source ->
            forM_ table $ \row ->
                it (label row) $
                    withHeld source mine $ \_ held -> do
                        run <-
                            signTx
                                Cwt
                                held
                                (expectedWords (rowExpecting row) <> allowWords (rowAllow row))
                                (txFor (rowRole row))
                        -- the run ended as the table says, so that no
                        -- announcement is the refusal's and not a command
                        -- line that was not read
                        runExit run
                            `shouldBe` (if rowOutcome row == Refused then ExitFailure 21 else ExitSuccess)
                        length (announcements run)
                            `shouldBe` (if rowOutcome row == Refused then 0 else 1)
    describe "expected key hash syntax" $ do
        forEachSource $ \source ->
            forM_ malformed $ \(what, value) ->
                it ("is a usage error, nothing read or done, for " <> what) $
                    withHeld source mine $ \_ held -> do
                        -- the control: a well formed hash in the same place signs
                        let tx = txRequiring [mine]
                        control <- signTx Cwt held ["--expected-key-hash", hashHex mine] tx
                        assertSignedBy mine tx control
                        run <- signTx Cwt held ["--expected-key-hash", value] tx
                        runExit run `shouldBe` ExitFailure 1
                        runOut run `shouldBe` ""
                        announcements run `shouldBe` []
                        runErr run `shouldSatisfy` isInfixOf "--expected-key-hash"
        it
            "is a usage error before the key is opened: a missing key file is not reached"
            $ do
                let missing hash =
                        viaCwt
                            [ "sign-tx"
                            , "--signing-key"
                            , "no-such-key.skey"
                            , "--expected-key-hash"
                            , hash
                            ]
                            (txRequiring [mine])
                -- the control: with a well formed hash the key file is read, and refused
                control <- missing (hashHex mine)
                runExit control `shouldBe` ExitFailure 21
                runErr control `shouldSatisfy` isInfixOf "no-such-key.skey"
                run <- missing "abcd"
                runExit run `shouldBe` ExitFailure 1
                runErr run `shouldNotSatisfy` isInfixOf "no-such-key.skey"
        it
            "is a usage error before a passphrase is read: a wrong one is not reached"
            $ withHeld Vault mine
            $ \dir held -> do
                writeFile (dir </> "wrong") "not the passphrase\n"
                let attempt hash =
                        invokeWith
                            Cwt
                            (dir </> "wrong")
                            ( ["sign-tx"]
                                <> heldWords held
                                <> ["--expected-key-hash", hash]
                            )
                            (txRequiring [mine])
                -- the control: with a well formed hash the passphrase is read, and refused
                control <- attempt (hashHex mine)
                runExit control `shouldBe` ExitFailure 21
                run <- attempt "abcd"
                runExit run `shouldBe` ExitFailure 1
                runErr run `shouldNotSatisfy` isInfixOf (dropPrefix (runErr control))
        forEachSource $ \source ->
            it "takes 56 hexadecimal characters in either case" $
                withHeld source mine $ \_ held -> do
                    let tx = txRequiring [mine]
                    forM_ [hashHex mine, map toUpper (hashHex mine)] $ \value -> do
                        run <- signTx Cwt held ["--expected-key-hash", value] tx
                        assertSignedBy mine tx run
    describe "command line only" $ do
        forEachSource $ \source -> do
            forM_ [Cwt, Host] $ \program ->
                forM_ allowVariables $ \(name, value) ->
                    it
                        ( show program
                            <> ": "
                            <> name
                            <> "="
                            <> value
                            <> " does not let an unlisted key sign"
                        )
                        $ withHeld source mine
                        $ \_ held -> do
                            let tx = txRequiring [other]
                            run <- signVia program [(name, value)] held [] tx
                            runExit run `shouldBe` ExitFailure 21
                            runOut run `shouldBe` ""
                            -- the flag, in the same environment, is what lets it sign
                            flagged <-
                                signVia program [(name, value)] held ["--allow-unlisted-key"] tx
                            runExit flagged `shouldBe` ExitSuccess
            forM_ expectedVariables $ \name ->
                it (name <> " does not make the key's hash an expected one") $
                    withHeld source mine $ \_ held -> do
                        let tx = txRequiring [mine]
                        run <- signVia Cwt [(name, hashHex other)] held [] tx
                        assertSignedBy mine tx run
                        -- the flag, in the same environment, is what refuses it
                        flagged <-
                            signVia
                                Cwt
                                [(name, hashHex other)]
                                held
                                ["--expected-key-hash", hashHex other]
                                tx
                        runExit flagged `shouldBe` ExitFailure 21
                        -- the variable names the key's own hash and the flag another's:
                        -- the flag decides, whatever the variable says
                        opposed <-
                            signVia
                                Cwt
                                [(name, hashHex mine)]
                                held
                                ["--expected-key-hash", hashHex other]
                                tx
                        runExit opposed `shouldBe` ExitFailure 21
                        runOut opposed `shouldBe` ""
                        -- and the other way round: the flag names the key's hash,
                        -- the variable another's, and the key signs
                        agreed <-
                            signVia
                                Cwt
                                [(name, hashHex other)]
                                held
                                ["--expected-key-hash", hashHex mine]
                                tx
                        assertSignedBy mine tx agreed
        forEachSource $ \source ->
            forM_ configurations $ \(what, contents) ->
                it ("a configuration file with " <> what <> " changes nothing") $
                    withHeld source mine $ \dir held -> do
                        let file = dir </> "config.yaml"
                        writeFile file contents
                        let configured = ["--wallet-config", file]
                        unlisted <- signTx Cwt held configured (txRequiring [other])
                        runExit unlisted `shouldBe` ExitFailure 21
                        runOut unlisted `shouldBe` ""
                        let tx = txRequiring [mine]
                        listed <- signTx Cwt held configured tx
                        assertSignedBy mine tx listed
                        -- the flag, in the same configuration, still decides
                        flagged <-
                            signTx
                                Cwt
                                held
                                (configured <> ["--expected-key-hash", hashHex other])
                                tx
                        runExit flagged `shouldBe` ExitFailure 21
    describe "mounted host" $ do
        forEachSource $ \source ->
            forM_ table $ \row ->
                it (label row <> ": the host gives what cwt gives") $
                    withHeld source mine $ \_ held -> do
                        let more =
                                expectedWords (rowExpecting row)
                                    <> allowWords (rowAllow row)
                            tx = txFor (rowRole row)
                        theirs <- signTx Cwt held more tx
                        ours <- inCwtWords Host <$> signTx Host held more tx
                        runExit ours `shouldBe` runExit theirs
                        runOut ours `shouldBe` runOut theirs
                        runErr ours `shouldBe` runErr theirs
                        runExit ours
                            `shouldBe` ( if rowOutcome row == Refused
                                            then ExitFailure 21
                                            else ExitSuccess
                                       )
        it "takes both flags in its own page of the command" $ do
            run <- viaHost ["sign-tx", "--help"] ""
            runExit run `shouldBe` ExitSuccess
            runOut run `shouldSatisfy` isInfixOf "--expected-key-hash"
            runOut run `shouldSatisfy` isInfixOf "--allow-unlisted-key"
    describe "help" $ do
        it
            "lists both flags with a description, the expected hash before the override"
            $ do
                run <- viaCwt ["sign-tx", "--help"] ""
                runExit run `shouldBe` ExitSuccess
                let page = lines (runOut run)
                    entry flag =
                        filter (("  " <> flag <> " ") `isPrefixOf`) page
                case (entry "--expected-key-hash", entry "--allow-unlisted-key") of
                    ([expected], [allow]) -> do
                        -- a description follows the flag on its line
                        length (words expected) `shouldSatisfy` (> 4)
                        length (words allow) `shouldSatisfy` (> 4)
                        (elemIndex expected page < elemIndex allow page)
                            `shouldBe` True
                    found ->
                        expectationFailure
                            ("each flag once on the page, found " <> show found)
        it "gives the hash of a key as the example of --expected-key-hash" $ do
            run <- viaCwt ["sign-tx", "--help"] ""
            runOut run `shouldSatisfy` isInfixOf "(example: "
            runOut run
                `shouldSatisfy` isInfixOf "--expected-key-hash HASH"
        it "shows the key source routes before the two flags" $ do
            run <- viaCwt ["sign-tx", "--help"] ""
            let page = lines (runOut run)
                at flag = elemIndex True (map (("  " <> flag <> " ") `isPrefixOf`) page)
            at "--signing-key-vault" `shouldSatisfy` isJust
            (at "--signing-key-vault" < at "--expected-key-hash")
                `shouldBe` True
        it
            "is on the wallet page with a command line that uses --expected-key-hash and says the default changed"
            $ do
                page <- readFile "docs/wallet.md"
                let signTxLines = filter ("cwt sign-tx" `isInfixOf`) (lines page)
                signTxLines
                    `shouldSatisfy` any (isInfixOf "--expected-key-hash")
                signTxLines
                    `shouldSatisfy` any (isInfixOf "--allow-unlisted-key")
                page `shouldSatisfy` isInfixOf "changes the default"
  where
    -- the first digit replaced by a character whose low byte is that digit
    lookalike [] = []
    lookalike (digit : rest) = toEnum (0x100 + fromEnum digit) : rest
    malformed =
        [ ("55 hexadecimal characters", take 55 (hashHex mine))
        , ("57 hexadecimal characters", hashHex mine <> "0")
        ,
            ( "56 characters one of which is not hexadecimal"
            , 'g' : drop 1 (hashHex mine)
            )
        , ("a 0x prefix", "0x" <> hashHex mine)
        ,
            ( "56 characters one of which is a non-ASCII character that truncates to the hexadecimal digit it replaces"
            , lookalike (hashHex mine)
            )
        , ("no characters", "")
        ,
            ( "a value with spaces"
            , take 28 (hashHex mine) <> " " <> drop 29 (hashHex mine)
            )
        ]
    allowVariables =
        [ (name, value)
        | name <-
            [ "CWT_ALLOW_UNLISTED_KEY"
            , "CWT_SIGN_TX_ALLOW_UNLISTED_KEY"
            ]
        , value <- ["true", "1"]
        ]
    expectedVariables = ["CWT_EXPECTED_KEY_HASH", "CWT_SIGN_TX_EXPECTED_KEY_HASH"]
    configurations =
        [ ("allow-unlisted-key", "allow-unlisted-key: true\n")
        ,
            ( "sign-tx: allow-unlisted-key"
            , "sign-tx:\n  allow-unlisted-key: true\n"
            )
        , ("expected-key-hash", "expected-key-hash: " <> hashHex other <> "\n")
        ]

-- | A run of @sign-tx@ with variables added to the environment.
signVia
    :: Program -> [(String, String)] -> Held -> [String] -> String -> IO Run
signVia program environment held more =
    invokeFull
        program
        environment
        (heldDescriptor held)
        (via program <> ["sign-tx"] <> heldWords held <> more)

-- | A refusal line without its program name and its line ending.
dropPrefix :: String -> String
dropPrefix = takeWhile (/= '\n') . drop 5

-- | The pure decision of a row of the table, against the outcome it names.
decisionExamples :: [Int] -> Spec
decisionExamples numbers =
    describe "the decision function" $
        forM_ (rowsNumbered numbers) $ \row ->
            it (label row) $
                decideSignTx
                    (hashOf <$> rowExpecting row)
                    (rowAllow row)
                    (keyHashBytes (runtimeKey mine))
                    (signersOf (rowRole row))
                    `shouldBe` decisionOf row
  where
    hashOf = \case
        Own -> keyHashBytes (runtimeKey mine)
        Another -> keyHashBytes (runtimeKey other)
    signersOf = \case
        Required -> Set.singleton (keyHashBytes (runtimeKey mine))
        NoSigners -> Set.empty
        OtherSigner -> Set.singleton (keyHashBytes (runtimeKey other))
    decisionOf row = case (rowOutcome row, rowExpecting row) of
        (Signed, _) -> SignPlainly
        (SignedWithNotice, _) -> SignAcknowledged
        (Refused, Just Another) ->
            RefuseMismatch
                (keyHashBytes (runtimeKey other))
                (keyHashBytes (runtimeKey mine))
        (Refused, _) -> RefuseUnlisted (keyHashBytes (runtimeKey mine))

-- | A small pool of key hashes, so that the same hash meets itself.
genHash :: Gen BS.ByteString
genHash = elements (keyHashBytes . runtimeKey <$> [1 .. 4])

-- | A mismatch is refused whatever else is given.
mismatchProperty :: Spec
mismatchProperty =
    it "the decision refuses a mismatch whatever else is given" $
        property $
            forAll genHash $ \key ->
                forAll genHash $ \wanted ->
                    forAll genSigners $ \signers ->
                        forAll genBool $ \allow ->
                            wanted /= key ==>
                                decideSignTx (Just wanted) allow key signers
                                    == RefuseMismatch wanted key

-- | The override is the only way to the notice, and reaches only a key not listed.
acknowledgementProperty :: Spec
acknowledgementProperty =
    it
        "the decision acknowledges only with the flag, and only a key that is not listed"
        $ property
        $ forAll (elements [Nothing, Just 1, Just 2, Just 3, Just 4])
        $ \wanted ->
            forAll genHash $ \key ->
                forAll genSigners $ \signers ->
                    forAll genBool $ \allow ->
                        case decideSignTx
                            (keyHashBytes . runtimeKey <$> wanted)
                            allow
                            key
                            signers of
                            SignAcknowledged ->
                                allow && not (key `Set.member` signers)
                            SignPlainly -> key `Set.member` signers
                            RefuseUnlisted _ ->
                                not allow && not (key `Set.member` signers)
                            RefuseMismatch _ _ -> True

genSigners :: Gen (Set.Set BS.ByteString)
genSigners = Set.fromList <$> listOf genHash

genBool :: Gen Bool
genBool = elements [False, True]
