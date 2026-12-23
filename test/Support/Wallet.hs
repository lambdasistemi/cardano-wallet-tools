{- |
Module      : Support.Wallet
Description : Running the wallet programs and reading the tree, for the specs
License     : Apache-2.0

Two programs carry the one wallet tree: @cwt@ and the example host,
which mounts it under @wallet@ beside an unrelated command. The specs
run both as processes, the way a person does, and compare what comes
back. Nothing here calls the code that renders a page or a refusal:
the expected text is either read from a committed snapshot or taken
from the other program.
-}
module Support.Wallet
    ( -- * Running a program
      Run (..)
    , Program (..)
    , programName
    , invoke
    , invokeWith
    , invokeFull
    , childEnvironment
    , invokeEnv
    , invokeDetached
    , viaCwt
    , viaHost
    , failed
    , withoutNoRulesLine

      -- * Comparing the two programs
    , hostPrefix
    , asCwt
    , Line (..)
    , corpus
    , witnessFilesIn

      -- * Reading the tree
    , parseWallet
    , parseWalletWith
    , parseWalletOn
    , sourceOf
    , sealOf
    , firstLine
    , commandPaths
    , settingsOfPath
    ) where

import Cardano.Wallet.Tools.Cli.Vault
    ( SigningKeySource
    , VaultSealOptions
    )
import Cardano.Wallet.Tools.Wallet
    ( WalletCommand (..)
    , WalletMount (..)
    , defaultWalletMount
    , walletParser
    )
import Cardano.Wallet.Tools.Wallet.Command.SignTx (SignTxOptions (..))
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Text qualified as T
import OptEnvConf (Parser)
import OptEnvConf.Args qualified as Args
import OptEnvConf.Capability (allCapabilities)
import OptEnvConf.Doc
    ( AnyDocs (..)
    , CommandDoc (..)
    , SetDoc
    , parserDocs
    )
import OptEnvConf.EnvMap qualified as EnvMap
import OptEnvConf.Error (ParseError)
import OptEnvConf.Run (runParserOn)
import Support.Payment (payee, renderAddress)
import Support.Vault (ageDecrypt, readPassphraseFixture)
import System.Directory (findExecutable, listDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)
import System.Process
    ( env
    , new_session
    , proc
    , readCreateProcessWithExitCode
    , readProcessWithExitCode
    )

-- | What a run of a program left: exit status and both streams.
data Run = Run
    { runExit :: ExitCode
    , runOut :: String
    , runErr :: String
    }
    deriving stock (Eq, Show)

failed :: Run -> Bool
failed run = runExit run /= ExitSuccess

{- | What a run without a rule set package and without a context layer
says on standard error besides the two lines that say so. Those lines
must be the first two and each must be there once; when they are not,
the text comes back marked as what it is not, so that no assertion on
the rest can take it for them.
-}
withoutNoRulesLine :: String -> String
withoutNoRulesLine err = case lines err of
    first : second : rest
        | [first, second] == disclosures && all (`notElem` rest) disclosures ->
            unlines rest
    _ ->
        "<the first lines are not the ones that say no rules were applied and no context is in use, or one is repeated>\n"
            <> err
  where
    disclosures = ["no rules applied", "context: none in use"]

-- | The two programs the tree is mounted in.
data Program = Cwt | Host
    deriving stock (Eq, Show)

programName :: Program -> String
programName = \case
    Cwt -> "cwt"
    Host -> "wallet-host-example"

executable :: Program -> IO FilePath
executable program = do
    found <- findExecutable (programName program)
    case found of
        Just path -> pure path
        Nothing ->
            fail
                ( programName program
                    <> " is not on the search path of the specs, so what it does cannot be observed"
                )

-- | Run a program on arguments and standard input.
invoke :: Program -> [String] -> String -> IO Run
invoke program args stdin = do
    exe <- executable program
    (code, out, err) <- readProcessWithExitCode exe args stdin
    pure (Run code out err)

{- | Run a program with a file open on descriptor 3, as a person does
with @3<file@, and standard input.
-}
invokeWith :: Program -> FilePath -> [String] -> String -> IO Run
invokeWith program = invokeFull program []

{- | The environment of a child process: the variables a test names, and
of the parent's environment only those it does not name, so that each name
appears once and no reader of the environment can see the parent's value.
-}
childEnvironment
    :: [(String, String)] -> [(String, String)] -> [(String, String)]
childEnvironment added inherited =
    added <> filter ((`notElem` map fst added) . fst) inherited

{- | A run with variables added to the environment and a file given as
descriptor 3.
-}
invokeFull
    :: Program
    -> [(String, String)]
    -> FilePath
    -> [String]
    -> String
    -> IO Run
invokeFull program added descriptorFile args stdin = do
    exe <- executable program
    inherited <- getEnvironment
    (code, out, err) <-
        readCreateProcessWithExitCode
            ( ( proc
                    "sh"
                    ( [ "-c"
                      , "exec \"$0\" \"$@\" 3<" <> descriptorFile
                      , exe
                      ]
                        <> args
                    )
              )
                { env = Just (childEnvironment added inherited)
                }
            )
            stdin
    pure (Run code out err)

-- | The wallet tree as @cwt@ has it, at top level.
viaCwt :: [String] -> String -> IO Run
viaCwt = invoke Cwt

-- | The wallet tree as the host has it, under @wallet@.
viaHost :: [String] -> String -> IO Run
viaHost args = invoke Host ("wallet" : args)

-- * Comparing the two programs

-- | How the host names the tree in a page or a refusal.
hostPrefix :: String
hostPrefix = "wallet-host-example wallet"

-- | A host's text with its invocation prefix replaced by @cwt@.
asCwt :: String -> String
asCwt = replaceAll hostPrefix "cwt"

replaceAll :: String -> String -> String -> String
replaceAll needle replacement = go
  where
    go [] = []
    go text@(c : rest)
        | needle `isPrefixOf` text =
            replacement <> go (drop (length needle) text)
        | otherwise = c : go rest

{- | One command line of the recorded corpus: its arguments (given the
scratch directory of the run, for what a command creates), what is on
standard input, a file for descriptor 3 when it reads a passphrase, and
what the run left behind that is compared as well.
-}
data Line = Line
    { lineArgs :: FilePath -> [String]
    , lineStdin :: String
    , linePassphrase :: Maybe FilePath
    , lineLeft :: FilePath -> IO String
    }

{- | Every command line the programs are held to: the pages, the
refusals of a command line, refusals of what was asked, and commands
that succeed on the fixtures, with their input and what they write. The
arguments are those of @cwt@; the host adds @wallet@ in front.
-}
corpus :: IO [Line]
corpus = do
    unsignedHex <-
        readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
    pure (corpusOn unsignedHex)

corpusOn :: String -> [Line]
corpusOn unsignedHex =
    [ -- pages
      line ["--help"]
    , line ["seal", "--help"]
    , line ["sign-tx", "--help"]
    , line ["bundle", "--help"]
    , line ["bundle", "check", "--help"]
    , line ["create", "--help"]
    , line ["address", "--help"]
    , line ["sign", "--help"]
    , line ["submit", "--help"]
    , line ["send", "--help"]
    , -- a command line that cannot be read
      line ["sael"]
    , line ["bundle", "chek"]
    , line ["seal"]
    , line ["seal", "--bogus"]
    , line ["sign-tx"]
    , line
        [ "sign-tx"
        , "--signing-key"
        , golden "payment.skey"
        , "--expected-key-hash"
        , "not-a-hash"
        ]
    , line ["bundle", "check"]
    , line ["create"]
    , line ["address"]
    , line ["sign"]
    , line ["create", "--bogus"]
    , line ["submit"]
    , line ["submit", "b.json", "--witnesses", "w", "--network-magic", "42"]
    , line ["send"]
    , line ["send", "--to", "r"]
    , line
        [ "send"
        , "--to"
        , "r"
        , "--bundle"
        , "b.json"
        , "--signing-key"
        , golden "payment.skey"
        ]
    , passphrase
        [ "seal"
        , "--signing-key"
        , golden "payment.skey"
        , "--out"
        , "corpus-vault.age"
        , "--passphrase-fd"
        , "3"
        , "--work-factor"
        , "19"
        ]
    , -- what was asked is refused
      line ["bundle", "check", "no-such-bundle.json"]
    , line ["bundle", "check", fixture "PROVENANCE.md"]
    , line ["sign-tx", "--signing-key", "no-such-key.skey"]
    , (line ["sign-tx", "--signing-key", golden "payment.skey"])
        { lineStdin = "not hex\n"
        }
    , (line (signTxOn ["--expected-key-hash", wrongHash]))
        { lineStdin = unsignedHex
        }
    , (line ["sign-tx", "--signing-key", golden "wrong-payment.skey"])
        { lineStdin = unsignedHex
        }
    , passphrase
        [ "seal"
        , "--signing-key"
        , golden "payment.skey"
        , "--out"
        , fixture "payment.skey"
        , "--passphrase-fd"
        , "3"
        , "--work-factor"
        , "10"
        ]
    , passphrase
        [ "sign-tx"
        , "--signing-key-vault"
        , golden "xsk.vault.age"
        , "--passphrase-fd"
        , "3"
        ]
    , -- the new verbs refuse what was asked
      line
        [ "sign"
        , "no-such-bundle.json"
        , "--signing-key"
        , golden "payment.skey"
        ]
    , passphrase
        [ "address"
        , "--signing-key-vault"
        , "no-such-vault.age"
        , "--network-magic"
        , "42"
        , "--passphrase-fd"
        , "3"
        ]
    , passphrase
        [ "create"
        , "--out"
        , fixture "payment.skey"
        , "--network-magic"
        , "42"
        , "--passphrase-fd"
        , "3"
        ]
    , passphrase
        [ "sign"
        , "test/fixtures/bundle/singular-registry-create.json"
        , "--signing-key-vault"
        , golden "cli.vault.age"
        , "--network-magic"
        , "1"
        , "--passphrase-fd"
        , "3"
        ]
    , line
        [ "submit"
        , "no-such-bundle.json"
        , "--witnesses"
        , "no-such-witnesses"
        , "--koios-url"
        , "http://127.0.0.1:1/api/v1"
        , "--network-magic"
        , "42"
        ]
    , line (sendOn "not-an-address 5 ada")
    , line (sendOn (T.unpack (renderAddress payee) <> " 5 ada"))
    , -- what is asked is done
      passphrase
        [ "address"
        , "--signing-key-vault"
        , golden "cli.vault.age"
        , "--network-magic"
        , "42"
        , "--passphrase-fd"
        , "3"
        ]
    , ( passphrase' $ \dir ->
            [ "sign"
            , "test/fixtures/bundle/singular-registry-create.json"
            , "--signing-key"
            , "test/fixtures/bundle/singular-registry-create.skey"
            , "--out"
            , dir
            ]
      )
        { lineLeft = witnessFilesIn
        }
    , line ["bundle", "check", "test/fixtures/bundle/unsigned-bundle.json"]
    , (line ["sign-tx", "--signing-key", golden "payment.skey"])
        { lineStdin = unsignedHex
        }
    , (line (signTxOn ["--expected-key-hash", paymentHash]))
        { lineStdin = unsignedHex
        }
    , ( line
            [ "sign-tx"
            , "--signing-key"
            , golden "wrong-payment.skey"
            , "--allow-unlisted-key"
            ]
      )
        { lineStdin = unsignedHex
        }
    , ( passphrase
            [ "sign-tx"
            , "--signing-key-vault"
            , golden "cli.vault.age"
            , "--passphrase-fd"
            , "3"
            ]
      )
        { lineStdin = unsignedHex
        }
    , ( passphrase' $ \dir ->
            [ "seal"
            , "--signing-key"
            , golden "payment.skey"
            , "--out"
            , dir </> "sealed.age"
            , "--passphrase-fd"
            , "3"
            , "--work-factor"
            , "10"
            ]
      )
        { lineLeft = \dir -> sealedAs (dir </> "sealed.age")
        }
    ]
  where
    signTxOn more = ["sign-tx", "--signing-key", golden "payment.skey"] <> more
    -- the key hash of golden/payment.skey, as test/fixtures/vault/PROVENANCE.md
    -- records it from cardano-cli, and a hash that is not any golden key's
    paymentHash = "f3af2802b3df828e7b2f2c60d6d63cd0d0697dee1d551c6a7087a826"
    wrongHash = replicate 56 'f'
    sendOn recipient =
        [ "send"
        , "--to"
        , recipient
        , "--signing-key"
        , golden "payment.skey"
        , "--koios-url"
        , "http://127.0.0.1:1/api/v1"
        , "--network-magic"
        , "42"
        , "--yes"
        ]
    line args = Line (const args) "" Nothing (const (pure ""))
    passphrase args = passphrase' (const args)
    passphrase' args =
        (line [])
            { lineArgs = args
            , linePassphrase = Just (golden "passphrase")
            }
    fixture name = "test/fixtures/vault/" <> name
    golden name = fixture ("golden/" <> name)

{- | What a sealed vault is, as a person who opens it sees it: the
plaintext stock @age@ gives, and the mode of the file. The ciphertext is
random and is not compared.
-}
sealedAs :: FilePath -> IO String
sealedAs vault = do
    secret <- readPassphraseFixture "golden/passphrase"
    written <- BS.readFile vault
    (code, plaintext, _) <- ageDecrypt secret written
    mode <- fileMode <$> getFileStatus vault
    pure
        ( show code
            <> " "
            <> show (mode .&. 0o777)
            <> " "
            <> BC.unpack plaintext
        )

-- * Reading the tree

-- | Read arguments with the tree of @cwt@, no environment.
parseWallet
    :: [String] -> IO (Either (NonEmpty ParseError) WalletCommand)
parseWallet = parseWalletWith []

-- | Read arguments with the tree of @cwt@ and an environment.
parseWalletWith
    :: [(String, String)]
    -> [String]
    -> IO (Either (NonEmpty ParseError) WalletCommand)
parseWalletWith = parseWalletOn defaultWalletMount

-- | Read arguments with the tree of a host's mount and an environment.
parseWalletOn
    :: WalletMount
    -> [(String, String)]
    -> [String]
    -> IO (Either (NonEmpty ParseError) WalletCommand)
parseWalletOn mount environment args =
    runParserOn
        allCapabilities
        Nothing
        (walletParser mount)
        (Args.parseArgs args)
        (EnvMap.parse environment)
        Nothing

-- | Every command that does something, by the words that name it.
commandPaths :: Parser a -> [[String]]
commandPaths = go [] . parserDocs
  where
    go :: [String] -> AnyDocs a -> [[String]]
    go path = \case
        AnyDocsCommands _ commands' ->
            concatMap
                ( \command' ->
                    let path' = path <> [commandDocArgument command']
                    in  case go path' (commandDocs command') of
                            [] -> [path']
                            below -> below
                )
                commands'
        AnyDocsAnd docs -> concatMap (go path) docs
        AnyDocsOr docs -> concatMap (go path) docs
        AnyDocsSingle _ -> []

-- | The settings a command carries, by the words that name it.
settingsOfPath :: [String] -> Parser a -> [SetDoc]
settingsOfPath path parser = go path (parserDocs parser)
  where
    go :: [String] -> AnyDocs (Maybe SetDoc) -> [SetDoc]
    go [] docs = settings docs
    go (word : rest) docs = case commandsOf docs of
        [] -> []
        cs ->
            concat
                [ go rest (commandDocs c)
                | c <- cs
                , commandDocArgument c == word
                ]
    commandsOf = \case
        AnyDocsCommands _ cs -> cs
        AnyDocsAnd ds -> concatMap commandsOf ds
        AnyDocsOr ds -> concatMap commandsOf ds
        AnyDocsSingle _ -> []
    settings = \case
        AnyDocsCommands _ _ -> []
        AnyDocsAnd ds -> concatMap settings ds
        AnyDocsOr ds -> concatMap settings ds
        AnyDocsSingle Nothing -> []
        AnyDocsSingle (Just s) -> [s]

-- | The key source @sign-tx@ reads from a command line, in the tree.
sourceOf :: [String] -> IO (Either String SigningKeySource)
sourceOf args =
    parseWallet ("sign-tx" : args) >>= \case
        Right (SignTx options) -> pure (Right (signTxKey options))
        Right other -> pure (Left ("another command: " <> show other))
        Left refusal -> pure (Left (show refusal))

-- | What @seal@ reads from a command line, in the tree.
sealOf :: [String] -> IO (Either String VaultSealOptions)
sealOf args =
    parseWallet ("seal" : args) >>= \case
        Right (Seal options) -> pure (Right options)
        Right other -> pure (Left ("another command: " <> show other))
        Left refusal -> pure (Left (show refusal))

-- | The first line of a text, empty when there is none.
firstLine :: String -> String
firstLine = foldr const "" . lines

-- | Run a program with variables added to its environment.
invokeEnv
    :: Program -> [(String, String)] -> [String] -> String -> IO Run
invokeEnv program added args stdin = do
    exe <- executable program
    inherited <- getEnvironment
    (code, out, err) <-
        readCreateProcessWithExitCode
            (proc exe args){env = Just (childEnvironment added inherited)}
            stdin
    pure (Run code out err)

{- | The witness files a run left in a directory: each name with the text
it holds, in the order of the names.
-}
witnessFilesIn :: FilePath -> IO String
witnessFilesIn dir = do
    names <- sort . filter (".witness" `isSuffixOf`) <$> listDirectory dir
    unlines
        <$> mapM
            (\name -> ((name <> " ") <>) <$> readFile (dir </> name))
            names

{- | Run a program in a session of its own, with no controlling terminal,
so that a command that falls through to asking on @\/dev\/tty@ is refused
at once and never waits for a person.
-}
invokeDetached
    :: Program -> [(String, String)] -> [String] -> IO Run
invokeDetached program added args = do
    exe <- executable program
    inherited <- getEnvironment
    (code, out, err) <-
        readCreateProcessWithExitCode
            (proc exe args)
                { env = Just (childEnvironment added inherited)
                , new_session = True
                }
            ""
    pure (Run code out err)
