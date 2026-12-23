{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.BeforeSigning
Description : Stages for what a signer reads right before the passphrase
License     : Apache-2.0

A stage with a bundle of the test, vaults made with stock @age@
parameters, a context layer whose vault records @cwt context vault@
wrote, and the built @cwt@ on a terminal that a person answers. Nothing
here calls the code under test to know what it should say.
-}
module Support.BeforeSigning
    ( -- * Stages
      withSignStage
    , listing
    , signersAre
    , recordVaults
    , identitiesVault

      -- * Keys, as the test knows them
    , addressOn
    , testnet
    , mainnet
    , txIdentity
    , shortIdentity

      -- * What a run wrote
    , Ran (..)
    , cwtAt
    , onDescriptor
    , signOnDescriptor
    , signOnTerminal
    , signArguments
    , cwtOnWatchedTerminal
    , echoIsOff
    , cwtOnTerminal
    , blockOf
    , blockHeader
    , afterBlock
    , withoutBlock
    , asBefore
    , utf8
    , terminalLines

      -- * Nothing secret is written
    , onTerminal
    , secretsIn
    , extendedPayload
    , extendedKey
    , stakeKeyBytes
    , Secret
    , fixtureSecrets
    , waysToWrite

      -- * A run that signed
    , signedInto
    , printed

      -- * The lines of the block
    , unknownLine
    , expectedLine
    , writesLine
    , noRulesWarning
    , compareIdentityLine
    ) where

import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , SignKeyDSIGN
    , rawSerialiseSignKeyDSIGN
    )
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , encodeBundle
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, when)
import Data.Aeson
    ( Value
    , encode
    , object
    , withObject
    , (.:)
    , (.=)
    )
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.Char (toLower, toUpper)
import Data.List
    ( isInfixOf
    , isPrefixOf
    , isSuffixOf
    , stripPrefix
    , (\\)
    )
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
import GHC.IO.Encoding qualified as Encoding
import GHC.IO.Handle (hDuplicateTo)
import Support.Context
    ( PassRun (..)
    , Stage (..)
    , contextAt
    , filesOf
    , signArgs
    , signAt
    , testKey
    , withContextStage
    )
import Support.Context qualified as Context
import Support.Ledger
    ( ConwayTx
    , bundleOf
    , fixedKey
    , hexOf
    , identityOf
    , keyHashBytes
    , strangerKey
    , thirdKey
    , verKeyBytes
    )
import Support.Offline
    ( expectedAddress
    , otherPassphrase
    , secretText
    , sendPassphrase
    , skeyEnvelope
    )
import Support.RuleRuns (allKeep)
import Support.Terminal
    ( Outcome (..)
    , Step
    )
import Support.Terminal qualified as Terminal
import Support.Vault (withTempDir)
import Support.Wallet (Run (..))
import System.Directory
    ( canonicalizePath
    , findExecutable
    , removeFile
    , setCurrentDirectory
    )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
    ( IOMode (WriteMode)
    , hClose
    , hFlush
    , hGetContents
    , openBinaryFile
    , stdout
    )
import System.Posix.IO
    ( OpenMode (ReadWrite)
    , closeFd
    , defaultFileFlags
    , fdWrite
    , openFd
    )
import System.Posix.Signals
    ( Handler (Catch)
    , installHandler
    , sigINT
    )
import System.Posix.Terminal
    ( TerminalMode (EnableEcho)
    , getTerminalAttributes
    , terminalMode
    )
import System.Process
    ( CreateProcess (..)
    , StdStream (..)
    , createProcess
    , getProcessExitCode
    , proc
    )
import Test.Hspec

-- | A stage with the bundle of three transactions and no vault yet.
withSignStage :: (Stage -> IO a) -> IO a
withSignStage action = withContextStage $ \stage -> do
    -- the path a process run there is told it is in
    real <- canonicalizePath (stageDir stage)
    listing stage allKeep 42 []
    action stage{stageDir = real}

{- | The bundle of the transactions on a network, its signers the fixed
key's and then the addresses added.
-}
listing :: Stage -> [ConwayTx] -> Word32 -> [String] -> IO ()
listing stage txs magic others = do
    let bundle = bundleOf txs
    BS.writeFile (stageDir stage </> "bundle.json") $
        encodeBundle
            bundle
                { bundleNetworkMagic = magic
                , bundleSigners = case bundleSigners bundle of
                    own :| rest -> own :| rest <> map T.pack others
                }

-- | The bundle of the three transactions with exactly these signers.
signersAre :: Stage -> NonEmpty String -> IO ()
signersAre stage signers =
    BS.writeFile (stageDir stage </> "bundle.json") $
        encodeBundle
            (bundleOf allKeep){bundleSigners = fmap T.pack signers}

{- | Vault records written by @cwt context vault@ and committed: each is
the arguments of one run.
-}
recordVaults :: Stage -> [[String]] -> IO ()
recordVaults stage records = do
    ok ["init"]
    forM_ records (ok . ("vault" :))
    ok ["commit"]
  where
    ok args = do
        run <- contextAt stage args
        (args, runExit run, runErr run)
            `shouldBe` (args, ExitSuccess, "")

{- | The plaintext of a vault of named identities, as the tools that write
several keys into one vault write it.
-}
identitiesVault
    :: [(String, SignKeyDSIGN Ed25519DSIGN)] -> ByteString
identitiesVault identities =
    BSL.toStrict . encode $
        object
            [ "cardanoTxSignVault"
                .= object
                    [ "version" .= (1 :: Int)
                    , "identities" .= object (map one identities)
                    ]
            ]
  where
    one (label, key) =
        Key.fromString label
            .= object
                [ "label" .= label
                , "keyHash" .= hexOf (keyHashBytes key)
                , "source"
                    .= object
                        [ "kind" .= ("cardano-cli-skey" :: String)
                        , "keyEnvelope" .= envelope key
                        ]
                ]
    envelope key =
        either error id $
            Aeson.eitherDecodeStrict @Value (skeyEnvelope key)

-- | The enterprise address of a key on a network.
addressOn :: Word32 -> SignKeyDSIGN Ed25519DSIGN -> String
addressOn magic = T.unpack . expectedAddress magic . verKeyBytes

testnet, mainnet :: Word32
testnet = 42
mainnet = 764824073

txIdentity :: ConwayTx -> String
txIdentity = hexOf . identityOf

shortIdentity :: ConwayTx -> String
shortIdentity tx = take 8 (txIdentity tx) <> utf8 "…"

{- | A text as its UTF-8 bytes, one character each: how the terminal
harness reads what is written to it.
-}
utf8 :: String -> String
utf8 = BC.unpack . TE.encodeUtf8 . T.pack

{- | @cwt@ with the passphrase on descriptor 3, on a stage. The harness
writes the passphrase file and what was left of it; they are passed over
only while they hold just that, and are removed, so that a later run that
writes either is seen.
-}
onDescriptor :: Stage -> [String] -> IO PassRun
onDescriptor stage args = do
    let given = secretText <> "\n"
        harness (path, bytes) =
            (path == "passphrase" && bytes == given)
                || (path == "left" && bytes `BS.isSuffixOf` given)
    run <-
        lookingAtFiles harness (stageDir stage) $
            signAt stage [] args
    nothingSecret (runOut (passRun run) <> runErr (passRun run))
    forM_ ["passphrase", "left"] $ \name ->
        removeFile (stageDir stage </> name)
    pure run

-- | @sign@ with the vault of the name, its passphrase on descriptor 3.
signOnDescriptor :: Stage -> String -> [String] -> IO PassRun
signOnDescriptor stage vault extra =
    onDescriptor stage (signArgs vault extra)

-- | How a @cwt@ on a terminal ended.
data Ran = Ran
    { ranExit :: Int
    , ranOut :: String
    , ranEchoWasOff :: Bool
    , ranEchoAfter :: Bool
    }
    deriving stock (Eq, Show, Read)

-- | The arguments of @sign@ with a vault, with no passphrase descriptor.
signArguments :: String -> [String]
signArguments vault =
    ["sign", "bundle.json", "--signing-key-vault", vault]

-- | @sign@ with a vault on a terminal that answers the steps.
signOnTerminal
    :: Stage -> String -> [String] -> [Step] -> IO (Outcome Ran)
signOnTerminal stage vault extra =
    cwtOnTerminal stage [] (signArguments vault <> extra)

{- | The built @cwt@ on a pseudo terminal that is its controlling terminal
and its standard error. The terminal's echo is read while it runs and
after it ends.
-}
cwtOnTerminal
    :: Stage
    -> [(String, String)]
    -> [String]
    -> [Step]
    -> IO (Outcome Ran)
cwtOnTerminal = cwtOnTerminalSaying Nothing

{- | 'cwtOnTerminal', the terminal also told 'echoIsOff' for as long as its
echo is seen off: a step that waits for it types only then.
-}
cwtOnWatchedTerminal
    :: Stage -> [String] -> [Step] -> IO (Outcome Ran)
cwtOnWatchedTerminal stage = cwtOnTerminalSaying (Just echoIsOff) stage []

-- | What a watched terminal shows while its echo is off.
echoIsOff :: String
echoIsOff = "[the echo is off]"

cwtOnTerminalSaying
    :: Maybe String
    -> Stage
    -> [(String, String)]
    -> [String]
    -> [Step]
    -> IO (Outcome Ran)
cwtOnTerminalSaying saidWhenOff stage added args steps = do
    exe <-
        findExecutable "cwt"
            >>= maybe (fail "cwt is not on the path") pure
    inherited <- getEnvironment
    let kept =
            [ (name, value)
            | (name, value) <- inherited
            , not ("CWT_" `isPrefixOf` name)
            , name `notElem` map fst set
            ]
        set =
            added
                <> [ ("XDG_CONFIG_HOME", stageXdg stage)
                   , ("HOME", stageDir stage </> "home")
                   ]
    outcome <- onTerminal (stageDir stage) steps $ do
        -- the arguments are the UTF-8 of the text given, also when the
        -- suite itself runs with no locale; only this process changes
        Encoding.setForeignEncoding Encoding.utf8
        -- Ctrl-C reaches the whole terminal; the one that watches stays
        _ <- installHandler sigINT (Catch (pure ())) Nothing
        (Just typedIn, Just out, _, process) <-
            createProcess
                (proc exe args)
                    { env = Just (set <> kept)
                    , cwd = Just (stageDir stage)
                    , std_in = CreatePipe
                    , std_out = CreatePipe
                    }
        -- what it reads from standard input is empty
        hClose typedIn
        tty <- openFd "/dev/tty" ReadWrite defaultFileFlags
        let echo =
                terminalMode EnableEcho <$> getTerminalAttributes tty
            -- how often the echo was seen off so far
            watch :: Int -> IO (ExitCode, Bool)
            watch seenOff = do
                on <- echo
                getProcessExitCode process >>= \case
                    Just code -> pure (code, seenOff > 0 || not on)
                    Nothing -> do
                        -- told a bounded number of times: a terminal
                        -- that never goes quiet would keep a step that
                        -- never comes from timing out
                        when (not on && seenOff < 200) $
                            forM_ saidWhenOff (fdWrite tty)
                        threadDelay 10000
                        watch (if on then seenOff else seenOff + 1)
        (code, off) <- watch 0
        said <- hGetContents out
        echoAfter <- length said `seq` echo
        closeFd tty
        pure
            Ran
                { ranExit = case code of
                    ExitSuccess -> 0
                    ExitFailure n -> n
                , ranOut = said
                , ranEchoWasOff = off
                , ranEchoAfter = echoAfter
                }
    nothingSecret (ranOut (outcomeResult outcome))
    pure outcome

blockHeader :: String
blockHeader = "before you sign:"

-- | The lines a terminal showed, without the carriage returns it adds.
terminalLines :: String -> [String]
terminalLines = map (filter (/= '\r')) . lines

{- | The lines of the block, from its header: the header and the indented
lines after it. Nothing when there is no block, and a failure when there
are two.
-}
blockOf :: [String] -> IO [String]
blockOf shown = case break (== blockHeader) shown of
    (_, []) -> pure []
    (_, header : rest) -> do
        rest `shouldSatisfy` notElem blockHeader
        pure (header : takeWhile ("  " `isPrefixOf`) rest)

-- | The lines after the block.
afterBlock :: [String] -> [String]
afterBlock =
    dropWhile ("  " `isPrefixOf`)
        . drop 1
        . dropWhile (/= blockHeader)

{- | What @sign@ wrote, without the block: the view and the program's own
lines, as the goldens recorded before there was a block hold them. Only
the block's own lines are taken out, in their order and number, so that
whatever else was written is left in what is compared. The newline that
ends what was written has to be there.
-}
withoutBlock :: String -> IO String
withoutBlock said = do
    take 1 (reverse said) `shouldBe` "\n"
    let (view, from) = break (== blockHeader) (lines said)
    case afterOwnLines view (drop 1 from) of
        Just following | not (null from) -> pure (unlines (view <> following))
        _ -> do
            expectationFailure
                ("no block of its own lines in what was written: " <> said)
            pure said

{- | What follows the block's own lines, when they are all there: one
transaction line for each transaction the view numbers, the network, the
view's rule line or the warning, the comparison asked of an identity that
is not pinned, the vault or key file, the signing key and what signing
does.
-}
afterOwnLines :: [String] -> [String] -> Maybe [String]
afterOwnLines view block = do
    identities <- case numbered of
        [] -> Nothing
        numbers -> Just numbers
    rest <-
        foldl' (\left i -> left >>= line (== i)) (Just block) identities
    rest' <-
        line ("  network: " `isPrefixOf`) rest
            >>= line (== rulesLine)
    compared <-
        if ", identity not pinned" `isSuffixOf` rulesLine
            then line (== compareIdentityLine) rest'
            else Just rest'
    line
        (\l -> "  vault: " `isPrefixOf` l || "  key file: " `isPrefixOf` l)
        compared
        >>= line ("  signing key: " `isPrefixOf`)
        >>= line
            ( \l ->
                "  signing writes one witness file per transaction in "
                    `isPrefixOf` l
                    && " and sends nothing" `isSuffixOf` l
            )
  where
    numbered =
        [ "  transaction: " <> identity
        | written <- view
        , ["transaction", _, "of", _, identity] <- [words written]
        ]
    rulesLine = case filter ("rule set: " `isPrefixOf`) view of
        applied : _ -> "  " <> applied
        [] -> noRulesWarning
    line accepted = \case
        l : following | accepted l -> Just following
        _ -> Nothing

{- | The same for a run that ended in a refusal, which now also says that
no witness was written: that is taken off the end of its last line.
-}
asBefore :: String -> IO String
asBefore said = do
    stripped <- lines <$> withoutBlock said
    case reverse stripped of
        refusal : earlier
            | Just was <-
                stripPrefix (reverse "; no witness written") (reverse refusal) ->
                pure (unlines (reverse (reverse was : earlier)))
        _ -> do
            expectationFailure
                ("the refusal does not say no witness was written: " <> said)
            pure said

{- | The recorded payload of a vault of one extended key, as
@cardano-addresses@ writes it: see @test\/fixtures\/vault\/PROVENANCE.md@.
-}
extendedPayload :: IO ByteString
extendedPayload =
    BS.readFile "test/fixtures/vault/golden/xsk.payload.json"

-- | The text of the extended key of a payload, and the hash of the key.
extendedKey :: ByteString -> Either String (String, String)
extendedKey payload =
    Aeson.eitherDecodeStrict payload >>= parseEither identity
  where
    identity = withObject "payload" $ \top -> do
        one <-
            top .: "cardanoTxSignVault"
                >>= (.: "identities")
                >>= (.: "addr_xsk_fixture")
        text <- one .: "source" >>= (.: "bech32")
        keyHash <- one .: "keyHash"
        pure (text, keyHash)

-- | The bytes of the stake key the fixtures put in a vault.
stakeKeyBytes :: ByteString
stakeKeyBytes = BS.replicate 32 5

-- | A secret of the fixtures, under the name the look gives it.
data Secret
    = -- | a text as it is typed
      Words String ByteString
    | -- | the bytes of a key
      Bytes String ByteString

{- | Every secret a fixture of these specs holds. A fixture with another
passphrase or key is added here.
-}
fixtureSecrets :: IO [Secret]
fixtureSecrets = do
    (text, _) <-
        either fail pure . extendedKey =<< extendedPayload
    bytes <- case Bech32.decodeLenient (T.pack text) of
        Right (_, part)
            | Just bytes <- Bech32.dataPartToBytes part -> pure bytes
        _ -> fail "the extended key of the payload does not decode"
    let (scalar, rest) = BS.splitAt 32 bytes
    pure
        [ Words "the passphrase" secretText
        , Words "the other passphrase" otherPassphrase
        , Words "the send passphrase" (BC.pack sendPassphrase)
        , Words "the extended key's text" (BC.pack text)
        , Bytes "the fixed key" (rawSerialiseSignKeyDSIGN fixedKey)
        , Bytes "the stranger key" (rawSerialiseSignKeyDSIGN strangerKey)
        , Bytes "the third key" (rawSerialiseSignKeyDSIGN thirdKey)
        , Bytes "the mainnet key" (rawSerialiseSignKeyDSIGN (testKey 1))
        , Bytes "the stake key" stakeKeyBytes
        , Bytes "the extended key's scalar" scalar
        , Bytes "the extended key's nonce" (BS.take 32 rest)
        ]

-- | What a written text holds of a secret: as it is, or as hex.
found :: String -> Secret -> [String]
found written = \case
    Words name typedAs -> asIs name typedAs <> asHex name typedAs
    Bytes name key ->
        asIs (name <> ", as bytes") key <> asHex name key
  where
    asIs name raw = [name | BC.unpack raw `isInfixOf` written]
    asHex name raw =
        [ name <> ", as hex"
        | BC.unpack (B16.encode raw) `isInfixOf` map toLower written
        ]

{- | Each way a secret may be written, and what the look then says of it:
as it is, and as hex in either case.
-}
waysToWrite :: Secret -> [(ByteString, [String])]
waysToWrite = \case
    Words name typedAs ->
        (typedAs, [name]) : hexed name typedAs
    Bytes name key ->
        (key, [name <> ", as bytes"]) : hexed name key
  where
    hexed name raw =
        [ (written, [name <> ", as hex"])
        | written <-
            [B16.encode raw, BC.map toUpper (B16.encode raw)]
        ]

-- | The names of the fixtures' secrets that a written text holds.
secretsIn :: String -> IO [String]
secretsIn written = concatMap (found written) <$> fixtureSecrets

nothingSecret :: String -> Expectation
nothingSecret written = secretsIn written >>= (`shouldBe` [])

{- | A run, and a look at every file it wrote below a directory: a witness
holds a public key and a signature, and nothing of the key. The files the
harness says it writes itself are passed over.
-}
lookingAtFiles
    :: ((FilePath, ByteString) -> Bool) -> FilePath -> IO a -> IO a
lookingAtFiles ofTheHarness directory run = do
    earlier <- filesOf directory
    result <- run
    later <- filesOf directory
    forM_ (later \\ earlier) $ \file@(path, bytes) ->
        unless (ofTheHarness file) $ do
            said <- secretsIn (BC.unpack bytes)
            (path, said) `shouldBe` (path, [])
    pure result

-- | A run that writes no file of the harness.
looking :: FilePath -> IO a -> IO a
looking = lookingAtFiles (const False)

{- | @cwt@ on the stage with variables added, and nothing secret in what
it wrote.
-}
cwtAt :: Stage -> [(String, String)] -> [String] -> IO Run
cwtAt stage added args = do
    run <-
        looking (stageDir stage) $
            Context.cwtAt stage added args
    nothingSecret (runOut run <> runErr run)
    pure run

{- | A command on a pseudo terminal, its standard output captured apart.
Nothing secret is on the terminal, on standard output, in what it answers
or in the files it wrote below the directory.
-}
onTerminal
    :: (Show a, Read a)
    => FilePath
    -> [Step]
    -> IO a
    -> IO (Outcome a)
onTerminal directory steps command =
    withTempDir "standard-output" $ \apart -> do
        let file = apart </> "standard-output"
        outcome <-
            looking directory $
                Terminal.onTerminal steps $ do
                    -- what it writes beside itself is under the look
                    setCurrentDirectory directory
                    writing <- openBinaryFile file WriteMode
                    hDuplicateTo writing stdout
                    result <- command
                    hFlush stdout
                    pure result
        said <- BC.unpack <$> BS.readFile file
        nothingSecret $
            outcomeTerminal outcome
                <> said
                <> show (outcomeResult outcome)
        -- what a command prints, it answers; nothing is left beside that
        said `shouldBe` ""
        pure outcome

{- | A run of @sign@ that signed into a directory: status 0, and on
standard output the witness file of each transaction and nothing else.
-}
signedInto :: FilePath -> [ConwayTx] -> Ran -> Expectation
signedInto directory txs ran =
    (ranExit ran, ranOut ran)
        `shouldBe` (0, printed directory (map txIdentity txs))

-- | The standard output of @sign@ that wrote these witnesses.
printed :: FilePath -> [String] -> String
printed directory identities =
    unlines
        [ directory </> identity <> ".witness"
        | identity <- identities
        ]

unknownLine :: String
unknownLine =
    "  signing key: unknown until the vault is unlocked; it is then compared with the bundle's signers before anything is signed"

-- | The expected key: what follows the address, and nothing more.
expectedLine :: String -> String
expectedLine shown =
    "  signing key: expected "
        <> shown
        <> ", as your context layer records for this vault; only the opened vault proves it"

writesLine :: FilePath -> String
writesLine directory =
    "  signing writes one witness file per transaction in "
        <> directory
        <> " and sends nothing"

noRulesWarning :: String
noRulesWarning =
    "  warning: no rules applied: no application rules were checked; to have them checked, stop and name the approved package with --rules"

compareIdentityLine :: String
compareIdentityLine =
    "  compare that identity with the one its publisher gave you, or pin it with --rules-identity"
