{- |
Module      : Cardano.Wallet.Tools.Wallet.MountSpec
Description : The tree mounted in a host is the tree of cwt
License     : Apache-2.0

The example host mounts the wallet tree under @wallet@ beside an
unrelated command. For every page and every recorded command line, the
successes included, with their input and what they write, the host's
standard output, standard error and exit status equal @cwt@'s once the
host's invocation prefix is replaced, byte for byte. Two things are
allowed to differ, and only on a help page: the library pads its tables
to their widest cell, so the padding at the end of a line follows the
width of the prefix; and the row of the program's own @--version@ is
not part of the tree.
-}
module Cardano.Wallet.Tools.Wallet.MountSpec (spec) where

import Cardano.Wallet.Tools.Wallet
    ( WalletCommand (..)
    , defaultWalletMount
    )
import Cardano.Wallet.Tools.Wallet.Command.SignTx (SignTxOptions (..))
import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.Mount: wallet-host-example wallet is cwt"
        $ do
            recorded <- runIO corpus
            forM_ recorded $ \l ->
                it
                    ( "gives what cwt gives for: "
                        <> unwords (lineArgs l "<scratch>")
                    )
                    $ withTempDir "mount-cwt"
                    $ \theirDir -> withTempDir "mount-host" $ \ourDir -> do
                        theirs <- ranBy Cwt theirDir l
                        ours <- ranBy Host ourDir l
                        scratched ourDir (asCwt (runOut ours))
                            `shouldBe` expectedOut l (scratched theirDir (runOut theirs))
                        scratched ourDir (asCwt (runErr ours))
                            `shouldBe` scratched theirDir (runErr theirs)
                        runExit ours `shouldBe` runExit theirs
                        ourLeft <- lineLeft l ourDir
                        theirLeft <- lineLeft l theirDir
                        ourLeft `shouldBe` theirLeft
            it "runs commands that succeed, so a host that refuses them differs" $ do
                statuses <-
                    mapM
                        ( \l -> withTempDir "mount-cwt" $ \dir ->
                            runExit <$> ranBy Cwt dir l
                        )
                        recorded
                length (filter (== ExitSuccess) statuses) `shouldSatisfy` (>= 8)
            it
                "runs the offline verbs: address and sign succeed in the corpus, create and each refuse"
                $ do
                    -- a page is not a command that did something: only the lines
                    -- that run a verb count
                    results <-
                        mapM
                            ( \l -> withTempDir "mount-cwt" $ \dir ->
                                (,) (take 1 (lineArgs l dir)) . runExit <$> ranBy Cwt dir l
                            )
                            (filter (notElem "--help" . flip lineArgs "") recorded)
                    forM_ ["address", "sign"] $ \verb ->
                        results `shouldSatisfy` elem ([verb], ExitSuccess)
                    results `shouldSatisfy` elem (["create"], ExitFailure 23)
                    results `shouldSatisfy` elem (["address"], ExitFailure 24)
                    results `shouldSatisfy` elem (["sign"], ExitFailure 25)
                    results `shouldSatisfy` elem (["submit"], ExitFailure 10)
                    results `shouldSatisfy` elem (["send"], ExitFailure 27)
            describe
                "the shared settings reach the command of the host as they reach the tree"
                $ forM_ sharedCases
                $ \(label, environment, args, config) ->
                    it label $
                        withTempDir "shared" $ \dir -> do
                            let file = dir </> "config.yaml"
                                withFile = maybe [] (const ["--wallet-config", file]) config
                            mapM_ (writeFile file) config
                            host <-
                                invokeEnv Host environment (["key-source"] <> args <> withFile) ""
                            tree <-
                                parseWalletOn
                                    defaultWalletMount
                                    environment
                                    (["sign-tx"] <> args <> withFile)
                            runExit host `shouldBe` ExitSuccess
                            runErr host `shouldBe` ""
                            case tree of
                                Right (SignTx options) ->
                                    runOut host `shouldBe` show (signTxKey options) <> "\n"
                                other -> expectationFailure (show (fmap show other))
            it "has an unrelated command of its own" $ do
                run <- invoke Host ["ping"] ""
                runExit run `shouldBe` ExitSuccess
                runOut run `shouldBe` "pong\n"
            it "lists the tree and the unrelated command in its own overview" $ do
                run <- invoke Host ["--help"] ""
                runExit run `shouldBe` ExitSuccess
                runOut run `shouldSatisfy` isInfixOf "  wallet "
                runOut run `shouldSatisfy` isInfixOf "  ping "
            it "states the wallet it embeds in its version" $ do
                run <- invoke Host ["--version"] ""
                cwt <- viaCwt ["--version"] ""
                runExit run `shouldBe` ExitSuccess
                runErr run `shouldBe` ""
                -- the program, then the version of the wallet, which is the
                -- one cwt states: the release and the commit
                [words (runOut run)]
                    `shouldBe` [ "wallet-host-example"
                                    : drop 1 (words (runOut cwt))
                               ]
                drop 1 (words (runOut run)) `shouldSatisfy` (not . null)
            describe "a command that is not given" $ do
                it "cwt: the library names the commands, status 1" $ do
                    run <- viaCwt [] ""
                    runExit run `shouldBe` ExitFailure 1
                    runOut run `shouldBe` ""
                    runErr run
                        `shouldSatisfy` isPrefixOf "Missing command, available commands:"
                it "host: the same of the tree under wallet, status 1" $ do
                    run <- viaHost [] ""
                    runExit run `shouldBe` ExitFailure 1
                    runOut run `shouldBe` ""
                    runErr run
                        `shouldSatisfy` isPrefixOf "Missing command, available commands:"
  where
    sharedCases =
        [ ("the flag", [], ["--signing-key", "f.skey"], Nothing)
        , ("the variable", [("CWT_SIGNING_KEY", "e.skey")], [], Nothing)
        ,
            ( "the vault variable"
            , [("CWT_SIGNING_KEY_VAULT", "v.age")]
            , ["--passphrase-fd", "3"]
            , Nothing
            )
        ,
            ( "a key of the wallet configuration file"
            , []
            , []
            , Just "signing-key: c.skey\n"
            )
        ,
            ( "the flag before the variable"
            , [("CWT_SIGNING_KEY", "e.skey")]
            , ["--signing-key", "f.skey"]
            , Nothing
            )
        ]
    -- the root page of the tree is the overview of cwt, with the row of its
    -- own --version; a host has its own
    expectedOut l out
        | lineArgs l "" == ["--help"] = withoutVersionRow out
        | otherwise = out
    ranBy program dir l =
        let args = case program of
                Cwt -> lineArgs l dir
                Host -> "wallet" : lineArgs l dir
        in  maybe
                (invoke program args (lineStdin l))
                (\file -> invokeWith program file args (lineStdin l))
                (linePassphrase l)

-- | A program's overview as the root page of a mounted tree has it.
withoutVersionRow :: String -> String
withoutVersionRow =
    unlines
        . filter (not . isInfixOf "Output version information")
        . lines

-- | A text with the scratch directory of a run replaced by a fixed word.
scratched :: FilePath -> String -> String
scratched dir = go
  where
    go [] = []
    go text@(c : rest)
        | dir `isPrefixOf` text = "<scratch>" <> go (drop (length dir) text)
        | otherwise = c : go rest
