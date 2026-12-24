{- |
Module      : Cardano.Wallet.Tools.Wallet
Description : The wallet command tree, mountable in any host
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The wallet commands as one @opt-env-conf@ parser and the runner that
performs them. A program (@cwt@, or a host that mounts the tree under
a command of its own) gets the same commands, flags, environment
variables, configuration keys and help from here, and declares none of
them.

The names are one set, the same in every program that contains the tree:
the environment variables are @CWT_*@, the flags are the flags, and one
configuration file, named by @--wallet-config@ or @CWT_CONFIG_FILE@ and
by default under @$XDG_CONFIG_HOME/cwt/@, belongs to the wallet library.
A host decides how its users invoke the tree, and may add names of its
own in front of the canonical ones: a flag, then the host's variable,
then the canonical variable, then the file, then the default. That is
'WalletMount'.

A command line the library cannot read ends as @opt-env-conf@ ends it.
A command the tree refuses after reading it ends with its own status,
listed in 'exitStatuses', which is never the status of a command line
that could not be read.
-}
module Cardano.Wallet.Tools.Wallet
    ( -- * The chain
      ChainBackend (..)
    , ProviderSettings (..)
    , unavailableChainBackend
    , koiosChainBackend
    , walletChainBackend

      -- * Submitting a bundle
    , SubmitTerms (..)
    , Waiting (..)
    , submitBundle
    , Receipt (..)
    , Entry (..)
    , Outcome (..)
    , How (..)
    , Point (..)

      -- * Mounting
    , WalletMount (..)
    , defaultWalletMount
    , walletSummary
    , walletVersion

      -- * The settings, for a host's own commands
    , walletSettings
    , walletNetwork
    , passphraseVariables
    , withWalletSettings
    , SigningKeySource

      -- * Exit statuses
    , exitStatuses
    , walletExamples
    , walletNotes

      -- * The tree
    , WalletCommand (..)
    , walletParser
    , runWallet
    , runWalletSigning
    , runWalletWaiting
    ) where

import Cardano.Wallet.Tools.Cli.Vault
    ( SigningKeySource (..)
    , VaultSealOptions
    , runVaultSeal
    )
import Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( CheckPassed (..)
    )
import Cardano.Wallet.Tools.Sign
    ( Signer
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( OpenedKey
    , signerFromKey
    )
import Cardano.Wallet.Tools.Wallet.Backend
    ( ChainBackend (..)
    , ProviderSettings (..)
    , koiosChainBackend
    , unavailableChainBackend
    )
import Cardano.Wallet.Tools.Wallet.Command.Address
    ( AddressOptions
    , addressParser
    , runAddress
    )
import Cardano.Wallet.Tools.Wallet.Command.BundleCheck
    ( BundleCheckCommand
    , bundleCheckParser
    , runBundleCheckCommand
    )
import Cardano.Wallet.Tools.Wallet.Command.Context
    ( ContextCommand
    , contextCommands
    , runContextCommand
    )
import Cardano.Wallet.Tools.Wallet.Command.Create
    ( CreateOptions
    , createParser
    , runCreate
    )
import Cardano.Wallet.Tools.Wallet.Command.LocalOverlay
    ( localOverlayParser
    , runLocalOverlay
    )
import Cardano.Wallet.Tools.Wallet.Command.Seal (sealParser)
import Cardano.Wallet.Tools.Wallet.Command.Send
    ( SendOptions (..)
    , runSendWaiting
    , sendParser
    , sendRefused
    )
import Cardano.Wallet.Tools.Wallet.Command.Sign
    ( SignOptions
    , runSign
    , signParser
    )
import Cardano.Wallet.Tools.Wallet.Command.SignTx
    ( SignTxOptions
    , runSignTx
    , signTxParser
    )
import Cardano.Wallet.Tools.Wallet.Command.Submit
    ( SubmitOptions (..)
    , SubmitTerms (..)
    , Waiting (..)
    , realWaiting
    , runSubmitWaiting
    , submitBundle
    , submitParser
    , submitStatuses
    )
import Cardano.Wallet.Tools.Wallet.Context.Store (presence)
import Cardano.Wallet.Tools.Wallet.Identity (builtVersion)
import Cardano.Wallet.Tools.Wallet.Receipt
    ( Entry (..)
    , How (..)
    , Outcome (..)
    , Point (..)
    , Receipt (..)
    , renderReceipt
    )
import Cardano.Wallet.Tools.Wallet.ReceiptExample (receiptExample)
import Cardano.Wallet.Tools.Wallet.ReceiptSummary (renderSummary)
import Cardano.Wallet.Tools.Wallet.Settings
    ( networkMagicSetting
    , signingKeySourceParser
    , walletConfiguration
    )
import Control.Monad.Trans.Except (runExceptT)
import Data.List (intercalate)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Version (Version)
import Data.Word (Word32)
import OptEnvConf
import System.Directory
    ( getHomeDirectory
    , makeAbsolute
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStr, hPutStrLn, stderr)

{- | What a host decides about the tree: how its users invoke it (the
words before a command, which a refusal and an example name) and,
optionally, a prefix of its own for the environment variables, read
before the canonical @CWT_@ ones. The names of the flags and of the
configuration keys are not the host's to change.
-}
data WalletMount = WalletMount
    { mountInvocation :: String
    -- ^ how the tree is invoked: @cwt@, or @host wallet@ in a host
    , mountEnvOverride :: Maybe String
    -- ^ a prefix, such as @HOST_@, that names every variable again
    }
    deriving stock (Eq, Show)

-- | The mount of @cwt@: the canonical names alone.
defaultWalletMount :: WalletMount
defaultWalletMount =
    WalletMount
        { mountInvocation = "cwt"
        , mountEnvOverride = Nothing
        }

{- | The version of the wallet a program embeds: the release of the library
and the commit it was built from, as @opt-env-conf@ states a version. A
host hands it to the library that runs it, so its @--version@ names
the wallet.
-}
walletVersion :: Version
walletVersion = builtVersion

-- | What the wallet commands are for, in one line.
walletSummary :: String
walletSummary =
    "Cardano wallet operator: keep a signing key in an age vault, check and sign"

-- | One constructor per command; only 'walletParser' builds one.
data WalletCommand
    = Seal VaultSealOptions
    | SignTx SignTxOptions
    | BundleCheck BundleCheckCommand
    | Create CreateOptions
    | Address AddressOptions
    | LocalOverlayOf AddressOptions
    | Sign SignOptions
    | Submit SubmitOptions
    | Send SendOptions
    | Context ContextCommand
    deriving stock (Eq, Show)

-- | The whole tree: every command and every setting.
walletParser :: WalletMount -> Parser WalletCommand
walletParser mount =
    withWalletSettings mount $
        commands
            [ command
                "seal"
                "Encrypt a signing key into an age scrypt vault"
                (Seal <$> sealParser)
            , command
                "sign-tx"
                "Attach a vkey witness to a transaction: CBOR hex on stdin, signed hex on stdout"
                (SignTx <$> signTxParser)
            , command
                "bundle"
                "Inspect bundles of unsigned transactions"
                ( commands
                    [ command
                        "check"
                        "Run the offline checks and the rules of a bundle file: no network, no key"
                        (BundleCheck <$> bundleCheckParser)
                    ]
                )
            , command
                "create"
                "Make a new signing key in a new age vault and print its address"
                (Create <$> createParser)
            , command
                "address"
                "Print the enterprise address of a signing key on a network"
                (Address <$> addressParser)
            , command
                "local-overlay"
                "Write the overlay of a signing key for sign --local-overlay: its payer and address"
                (LocalOverlayOf <$> localOverlayParser)
            , command
                "sign"
                "Sign the transactions of a bundle offline into detached witness files"
                (Sign <$> signParser)
            , command
                "submit"
                "Send a signed bundle and print its receipt; running it again sends only the rest"
                (Submit <$> submitParser)
            , command
                "send"
                "Pay ada and tokens from the wallet, or write the bundle for a key held elsewhere"
                (Send <$> sendParser)
            , command
                "context"
                "The signer's committed layer: rule set pins and own keys"
                (Context <$> contextCommands)
            ]

{- | The statuses the tree ends with. A command line that cannot be read
ends as @opt-env-conf@ ends it, with status 1; a command the tree
refuses after reading it ends with the status of that command.
-}
exitStatuses :: [(Int, String)]
exitStatuses =
    [ (0, "the command did what it was asked")
    ,
        ( 1
        , "the command line could not be read: opt-env-conf's own message on standard error, nothing done"
        )
    , (sealRefused, "seal refused: no vault was created")
    ,
        ( signTxRefused
        , "sign-tx refused: no signed transaction was written"
        )
    ,
        ( bundleCheckRefused
        , "bundle check refused: the file could not be read, the rule set package was refused or has another identity than the one pinned, or a check or a rule failed; one line per failure on standard error"
        )
    , (createRefused, "create refused: no vault was made")
    , (addressRefused, "address refused: no address was printed")
    , (localOverlayRefused, "local-overlay refused: no overlay was written")
    ,
        ( signRefused
        , "sign refused: no witness file was written, or the witness files that standard error names were written and could not be removed"
        )
    ,
        ( sendRefused
        , "send refused: nothing was signed, sent or written; standard error says why"
        )
    ]
        <> submitStatuses
        <> [
               ( contextRefused
               , "context refused: nothing was changed, or the line names what was"
               )
           ]

sealRefused, signTxRefused, bundleCheckRefused :: Int
sealRefused = 20
signTxRefused = 21
bundleCheckRefused = 22

localOverlayRefused :: Int
localOverlayRefused = 28

contextRefused :: Int
contextRefused = 29

createRefused, addressRefused, signRefused :: Int
createRefused = 23
addressRefused = 24
signRefused = 25

{- | Perform a command and say how it ended. It never exits the program:
the host decides what an exit status does.
-}
runWallet
    :: WalletMount -> ChainBackend -> WalletCommand -> IO ExitCode
runWallet = runWalletSigning signerFromKey

{- | The same, with the signer of @send@ made of the opened key given: a test
hands the command a signer that counts the signatures it is asked for.
-}
runWalletSigning
    :: (OpenedKey -> Signer IO)
    -> WalletMount
    -> ChainBackend
    -> WalletCommand
    -> IO ExitCode
runWalletSigning = runWalletWaiting realWaiting

{- | The same, the wait for a sent transaction taking its clock and its
sleep from the record given: a test hands it a clock it moves itself, so
the wait is judged without waiting.
-}
runWalletWaiting
    :: Waiting
    -> (OpenedKey -> Signer IO)
    -> WalletMount
    -> ChainBackend
    -> WalletCommand
    -> IO ExitCode
runWalletWaiting waiting signerOf mount backend = \case
    Seal options ->
        runVaultSeal options >>= \case
            Right () -> pure ExitSuccess
            Left refusal -> refuse sealRefused (T.unpack refusal)
    SignTx options ->
        runExceptT (runSignTx (mountInvocation mount) options) >>= \case
            Right () -> pure ExitSuccess
            Left refusal -> refuse signTxRefused refusal
    BundleCheck options ->
        runBundleCheckCommand (mountInvocation mount) options >>= \case
            Right passed -> do
                mapM_ (hPutStrLn stderr) (checkNotices passed)
                putStrLn (checkSummary passed)
                pure ExitSuccess
            Left failures ->
                hPutStr stderr (unlines failures)
                    >> pure (ExitFailure bundleCheckRefused)
    Create options ->
        runCreate (passphraseVariables mount) options >>= \case
            Right address -> TIO.putStrLn address >> pure ExitSuccess
            Left refusal -> refuse createRefused (T.unpack refusal)
    Address options ->
        runAddress (passphraseVariables mount) options >>= \case
            Right address -> TIO.putStrLn address >> pure ExitSuccess
            Left refusal -> refuse addressRefused (T.unpack refusal)
    LocalOverlayOf options ->
        runLocalOverlay (passphraseVariables mount) options >>= \case
            Right overlay -> TIO.putStr overlay >> pure ExitSuccess
            Left refusal -> refuse localOverlayRefused (T.unpack refusal)
    Sign options ->
        runSign (mountInvocation mount) (passphraseVariables mount) options >>= \case
            Right paths -> mapM_ putStrLn paths >> pure ExitSuccess
            Left refusal -> refuse signRefused (T.unpack refusal)
    Submit options ->
        runSubmitWaiting waiting (mountInvocation mount) backend options
    Send options ->
        runSendWaiting
            waiting
            signerOf
            (mountInvocation mount)
            (passphraseVariables mount)
            backend
            options
    Context options ->
        runContextCommand (mountInvocation mount) options >>= \case
            Right said -> mapM_ TIO.putStrLn said >> pure ExitSuccess
            Left refusal -> refuse contextRefused (T.unpack refusal)
  where
    refuse status message =
        hPutStrLn stderr (mountInvocation mount <> ": " <> message)
            >> pure (ExitFailure status)

-- | The variables of the canonical prefix.
canonicalPrefix :: String
canonicalPrefix = "CWT_"

{- | Every variable a setting reads, under the canonical prefix, and under
the host's own first when it has one.
-}
withEnvNames :: WalletMount -> Parser a -> Parser a
withEnvNames mount = parserMapSetting $ \s ->
    s{settingEnvVars = expand <$> settingEnvVars s}
  where
    expand vars =
        NE.fromList $
            maybe
                []
                (\host -> NE.toList (NE.map (prefixEnvVarSetting host) vars))
                (mountEnvOverride mount)
                <> NE.toList (NE.map (prefixEnvVarSetting canonicalPrefix) vars)

{- | The wallet configuration file in use and the default one: the one
named, or the one under the configuration directory of the user. Both are
the path as spelled, made absolute, and a link is not followed, so that
what cwt keeps beside the file is beside the name the user knows.
-}
walletConfigFiles :: WalletMount -> Parser (FilePath, FilePath)
walletConfigFiles mount =
    inUse <$> optional named <*> standard
  where
    inUse given fallback = (fromMaybe fallback given, fallback)
    standard =
        mapIO under . optional $
            setting
                [ help "Path to the XDG configuration directory"
                , reader str
                , env "XDG_CONFIG_HOME"
                , metavar "DIRECTORY"
                , hidden
                ]
    under directory = do
        configHome <-
            maybe
                ((</> ".config") <$> getHomeDirectory)
                pure
                directory
        makeAbsolute (configHome </> "cwt" </> "config.yaml")
    named =
        checkMapIO configFileExists . mapIO makeAbsolute . setting $
            ( [ reader str
              , metavar "FILE_PATH"
              , completer filePath
              , option
              , long "wallet-config"
              , help
                    "Wallet configuration file (default: $XDG_CONFIG_HOME/cwt/config.yaml)"
              ]
                <> [ unprefixedEnv (host <> "CONFIG_FILE")
                   | Just host <- [mountEnvOverride mount]
                   ]
                <> [unprefixedEnv (canonicalPrefix <> "CONFIG_FILE")]
            )
    configFileExists path =
        presence path >>= \case
            Left why ->
                pure . Left $
                    "cannot read the wallet configuration file: " <> T.unpack why
            Right True -> pure (Right path)
            Right False ->
                pure . Left $
                    "the wallet configuration file does not exist: " <> path

{- | An example command line of each command that writes, for an
invocation prefix: the page of the documentation shows them, for the
prefix of its program. The words of a command line are the command's,
whatever the prefix.
-}
walletExamples :: String -> [([String], [String])]
walletExamples invocation =
    [
        ( ["seal"]
        ,
            [ invocation
                <> " seal --signing-key payment.skey --out payment.age"
            ]
        )
    ,
        ( ["sign-tx"]
        ,
            [ invocation
                <> " sign-tx --signing-key-vault payment.age --expected-key-hash f3af2802b3df828e7b2f2c60d6d63cd0d0697dee1d551c6a7087a826 < tx.hex > signed.hex"
            , invocation
                <> " sign-tx --signing-key-vault payment.age --allow-unlisted-key < tx.hex > signed.hex"
            ]
        )
    ,
        ( ["bundle", "check"]
        ,
            [ invocation <> " bundle check bundle.json"
            , invocation <> " bundle check bundle.json --rules operator-rules"
            ]
        )
    ,
        ( ["create"]
        ,
            [ invocation
                <> " create --out alice.age --network-magic 42"
            ]
        )
    ,
        ( ["address"]
        ,
            [ invocation
                <> " address --signing-key-vault alice.age --network-magic 42"
            ]
        )
    ,
        ( ["sign"]
        ,
            [ invocation
                <> " sign bundle.json --signing-key-vault alice.age --out witnesses"
            , invocation
                <> " sign bundle.json --rules operator-rules --rules-identity sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855 --signing-key-vault alice.age"
            ]
        )
    ,
        ( ["submit"]
        ,
            [ invocation
                <> " submit bundle.json --witnesses witnesses --koios-url https://preprod.koios.rest/api/v1 --network-magic 1"
            ]
        )
    ,
        ( ["send"]
        ,
            [ invocation
                <> " send --to 'addr_test1... 5 ada' --signing-key-vault payment.age --koios-url https://preprod.koios.rest/api/v1 --network-magic 1"
            ]
        )
    ,
        ( ["context", "init"]
        ,
            [ invocation <> " context init"
            ]
        )
    ,
        ( ["context", "pin"]
        ,
            [ invocation <> " context pin rules-internal-movement"
            , invocation
                <> " context pin rules-internal-movement --identity sha256:5f568da4e3f5448304f4a530ac75f3f367bc8c42252bea80c488f818aca7d6ae"
            ]
        )
    ,
        ( ["context", "vault"]
        ,
            [ invocation
                <> " context vault alice.age addr_test1vz2xxh8kldpmj8pnkw90wx9gm3faq4z69vm4l8gw9593p8gg0unat"
            ]
        )
    ,
        ( ["context", "commit"]
        ,
            [ invocation <> " context commit"
            ]
        )
    ]

{- | The shared settings of the wallet, on their own: where a signing key
comes from (a vault with its passphrase source and identity, or a key
file), read from the flags, the variables and the keys of the wallet
configuration file that the tree reads, with the same names. A command of
a host that is not a wallet command takes its vault setting from here, and
a later slice adds the network and the provider to this group.

The wallet configuration file and the variables of the mount are
installed around it, as 'withWalletSettings' installs them around every
parser it is given.
-}
walletSettings :: WalletMount -> Parser SigningKeySource
walletSettings mount = withWalletSettings mount signingKeySourceParser

{- | Read a parser with the wallet's configuration file and the variables of
the mount: the flag @--wallet-config@, the variable @CWT_CONFIG_FILE@ and
the default file, and every variable under the canonical prefix and the
host's own. The tree is read this way, and a host reads its own commands
this way to share the settings.
-}
withWalletSettings :: WalletMount -> Parser a -> Parser a
withWalletSettings mount =
    withConfig (checkMapIO load (walletConfigFiles mount))
        . withEnvNames mount
  where
    load = fmap (fmap Just) . uncurry walletConfiguration

{- | The network setting of the wallet, on its own, for a command of a host
that is not a wallet command: the same flag, variable and key as the
tree reads, with the configuration file and the variables of the mount.
-}
walletNetwork :: WalletMount -> Parser Word32
walletNetwork mount = withWalletSettings mount networkMagicSetting

{- | The names of the development passphrase variable the program reads, in
the order it reads them: the host's own, when it has one, then the canonical.
-}
passphraseVariables :: WalletMount -> [String]
passphraseVariables mount =
    [host <> "PASSPHRASE" | Just host <- [mountEnvOverride mount]]
        <> [canonicalPrefix <> "PASSPHRASE"]

{- | A note on a command that the page of the documentation shows after its
help: what the help page cannot say. For @sign@, the one limit of its
cleanup.
-}
walletNotes :: [([String], String)]
walletNotes =
    [
        ( ["sign-tx"]
        , "`sign-tx` reads only the transaction on standard input, so the one role it can prove for the key is that the key hash is among the body's required signers. A key that is not one is refused with status 21, and nothing is written, unless `--allow-unlisted-key` is given: then it signs and standard error says so. This changes the default: `sign-tx` used to sign any transaction with any key, so a caller that signs a transaction with no required signers adds `--allow-unlisted-key` or lists the key as a required signer. `--expected-key-hash` refuses a key whose hash is another, with or without the flag, and takes 56 hexadecimal characters. Neither flag has a variable or a configuration key."
        )
    ,
        ( ["bundle", "check"]
        , "The rule set is a package directory, read as the [rule set package](https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/) specifies. `--rules-identity` pins its identity: a package with another identity is refused, and so is a pin with no package. Standard error says which rules were applied: for the package that was read, one line that ends its identity part with whether the identity was pinned, and the vocabulary after it, or, with no rule set package, one line that says so. A second line says which [context layer](context.md) is in use. `cwt` does not run the examples of a package.\n\n```\nrule set: <name> <version> <identity>, identity matched, vocabulary <iri> <vocabulary version>\nrule set: <name> <version> <identity>, identity not pinned, vocabulary <iri> <vocabulary version>\nno rules applied\n```"
        )
    ,
        ( ["sign"]
        , "If another program replaces a witness file while `sign` is rolling back after a failure, the replacement may be removed: the file is checked to be the one this command wrote just before it is removed, and not at the instant of removal."
        )
    ,
        ( ["sign"]
        , "The rule set package of `--rules` is read as the [rule set package](https://lambdasistemi.github.io/cardano-ledger-rdf/rule-set-package/) specifies, and `--rules-identity` pins its identity before the bundle, the key or the passphrase is read. The lines `sign` shows before it asks for the passphrase begin with the line that names the network and then the line that says which rules were applied and the line that says which context layer is in use, and a bundle refused by the rules is preceded, before the violations, by the line of the package that refused it and the line of the context layer:\n\n```\nrule set: <name> <version> <identity>, identity matched\nrule set: <name> <version> <identity>, identity not pinned\nno rules applied\n```\n\nThe first is for a package whose identity was pinned, the second for one that nothing pinned, the third when no rule set package applies. A committed [context layer](context.md) pins packages and declares the signer's own keys."
        )
    ,
        ( ["send"]
        , "A payment the wallet cannot cover is refused with status 27, and standard error says where the wallet's ada is: the ada and the number of outputs in each group, one line for each group that has an output, then what `send` can spend. `send` spends plain outputs and outputs holding tokens, and leaves alone every output that carries a reference script or a datum, at any amount. For an address that holds 527.9 ada, of which 61.4 ada is in outputs `send` can spend:\n\n```\ncwt: the wallet cannot cover the payment: short by 999939.952119 ada (1.352119 ada of it is the minimum ada of the outputs and the fee)\ncwt: the wallet holds 527.900000 ada in 12 outputs:\ncwt:   plain outputs: 59.100000 ada in 3 outputs\ncwt:   outputs holding tokens: 2.300000 ada in 2 outputs\ncwt:   outputs carrying a reference script: 460.800000 ada in 4 outputs\ncwt:   outputs carrying a datum and no reference script: 5.700000 ada in 3 outputs\ncwt: send can spend 61.400000 ada, in the plain outputs and the outputs holding tokens; it leaves alone the outputs carrying a reference script or a datum\n```\n\nThe balance a provider shows for the address includes the outputs `send` leaves alone, so it is more than `send` can spend."
        )
    ,
        ( ["submit"]
        , submitNote
        )
    ]

{- | The backend a program ships for a command: the Koios backend of
haskell-lockness for the provider settings of @submit@, and an
unavailable one for every command that does not touch the chain. A host
that mounts the tree may pass any backend of its own instead.
-}
walletChainBackend :: WalletCommand -> IO ChainBackend
walletChainBackend = \case
    Submit options -> koiosChainBackend (submitProvider options)
    Send options -> koiosChainBackend (sendProvider options)
    _ ->
        pure (unavailableChainBackend "this command does not use the chain")

{- | What @submit@ prints and when: the summary at a terminal and the JSON
receipt anywhere else, each shown for one run and rendered by the
program's own renderers from the same receipt.
-}
submitNote :: String
submitNote =
    intercalate
        "\n"
        [ "`submit` prints the receipt of the run on standard output. When standard output is a terminal and `--json` is not given it prints a summary, one fact per line: the outcome of the run and its reason when it has one, the hash of the bundle file it sent, and a line for each transaction of the bundle, in its order, with its identity, its outcome and, when confirmed, how (sent or found) and its point. For a run that sent the first transaction and found the second on the chain:"
        , ""
        , "```console"
        , shown (renderSummary receiptExample)
        , "```"
        , ""
        , "When standard output is not a terminal, in a pipe or a file, `submit` prints the JSON receipt, one line, which is what a script reads; the same run prints:"
        , ""
        , "```json"
        , shown (renderReceipt receiptExample)
        , "```"
        , ""
        , "`--json` prints the JSON receipt at a terminal too. `--receipt FILE` writes the JSON receipt to the file in every case, and the statuses are the same whatever is printed; when the copy was asked for and could not be completed (status 26 when everything was sent), `submit` prints the JSON receipt at a terminal too, so that nothing is lost. The summary does not carry what the builder claims each transaction does, nor the answer of the ledger to a refused transaction: the JSON receipt does."
        ]
  where
    shown = T.unpack . T.stripEnd . TE.decodeUtf8
