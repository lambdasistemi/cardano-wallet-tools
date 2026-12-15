{- |
Module      : Cardano.Wallet.Tools.Wallet.UsageErrorSpec
Description : What cwt says when the command line is wrong
License     : Apache-2.0

A command line that cannot be read is refused by @opt-env-conf@ in its
own words, on standard error, with the status it gives (1). A command
the tree refuses after reading it ends with a status of its own, which
is never 1, so a script tells the two apart. Every refusal names what is
wrong.
-}
module Cardano.Wallet.Tools.Wallet.UsageErrorSpec (spec) where

import Cardano.Wallet.Tools.Wallet (exitStatuses)
import Control.Monad (forM_)
import Data.List (isInfixOf, nub)
import Support.Wallet
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.UsageError: what cwt says to a wrong command line"
        $ do
            describe
                "exits as opt-env-conf exits (1), on standard error, naming what is wrong"
                $ forM_ refused
                $ \(label, args, named) ->
                    it label $ do
                        run <- viaCwt args ""
                        runExit run `shouldBe` ExitFailure 1
                        runOut run `shouldBe` ""
                        forM_ named $ \word ->
                            runErr run `shouldSatisfy` isInfixOf word
            it "names the cap when a work factor is above it" $ do
                run <-
                    viaCwt
                        [ "seal"
                        , "--signing-key"
                        , "k"
                        , "--out"
                        , "v"
                        , "--work-factor"
                        , "19"
                        ]
                        ""
                runExit run `shouldBe` ExitFailure 1
                runErr run `shouldSatisfy` isInfixOf "1 to 18"
            it "ends a refusal of what was asked with a status of its own" $ do
                run <- viaCwt ["bundle", "check", "no-such-bundle.json"] ""
                runExit run `shouldBe` ExitFailure 22
            it "keeps the statuses of the table apart" $ do
                let statuses = map fst exitStatuses
                nub statuses `shouldBe` statuses
                statuses `shouldSatisfy` elem 1
                length (filter (== 1) statuses) `shouldBe` 1
                forM_ [20, 21, 22, 23, 24, 25] $ \refusal ->
                    statuses `shouldSatisfy` elem refusal
                -- 2 and 10 to 19 are the statuses of the tools beside this one;
                -- submit takes Singular's where its outcome is the same
                forM_ [10, 11, 12, 13, 15] $ \submitted ->
                    statuses `shouldSatisfy` elem submitted
                statuses
                    `shouldSatisfy` all (`notElem` (2 : [14, 16, 17, 18, 19]))
  where
    refused =
        [
            ( "a command that does not exist"
            , ["sael"]
            , ["Unrecognised command: sael", "seal"]
            )
        ,
            ( "a subcommand that does not exist"
            , ["bundle", "chek"]
            , ["Unrecognised command: chek", "check"]
            )
        ,
            ( "a missing setting"
            , ["seal"]
            , ["--signing-key", "--out"]
            )
        ,
            ( "a flag that does not exist"
            ,
                [ "seal"
                , "--signing-key"
                , "k"
                , "--out"
                , "v"
                , "--bogus"
                ]
            , ["--bogus"]
            )
        , ("a missing key source", ["sign-tx"], ["--signing-key"])
        , ("a missing file", ["bundle", "check"], ["Missing argument: FILE"])
        ,
            ( "a missing vault path to create"
            , ["create"]
            , ["--out", "--network-magic"]
            )
        ,
            ( "a missing network for address"
            , ["address", "--signing-key", "k"]
            , ["--network-magic", "CWT_NETWORK_MAGIC"]
            )
        , ("a missing bundle to sign", ["sign"], ["Missing argument: FILE"])
        ,
            ( "a missing provider to submit to"
            , ["submit", "b.json", "--witnesses", "w", "--network-magic", "42"]
            , ["--koios-url", "CWT_KOIOS_URL"]
            )
        ,
            ( "a missing recipient to send to"
            ,
                [ "send"
                , "--signing-key"
                , "k"
                , "--koios-url"
                , "u"
                , "--network-magic"
                , "42"
                ]
            , ["--to"]
            )
        ,
            ( "a missing provider to send through"
            , ["send", "--to", "r", "--signing-key", "k", "--network-magic", "42"]
            , ["--koios-url", "CWT_KOIOS_URL"]
            )
        ,
            ( "a passphrase beside a plaintext key to sign with"
            , ["sign", "b.json", "--signing-key", "k", "--passphrase-fd", "3"]
            , ["--passphrase-fd"]
            )
        ,
            ( "a passphrase beside a plaintext key"
            ,
                [ "sign-tx"
                , "--signing-key"
                , "k"
                , "--passphrase-fd"
                , "3"
                ]
            , ["--passphrase-fd"]
            )
        ]
