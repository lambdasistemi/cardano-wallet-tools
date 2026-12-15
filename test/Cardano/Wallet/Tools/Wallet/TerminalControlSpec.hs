{- |
Module      : Cardano.Wallet.Tools.Wallet.TerminalControlSpec
Description : The means of typing at a terminal, shown on a command that already asks
License     : Apache-2.0

The specs of the confirmation of @send@ run the command on a terminal
that is typed at, or on none. That is only evidence if the means can
fail both ways, so it is first tried on a command that exists and asks
on its terminal: @address@ asks for the passphrase of a vault. Typed
the passphrase it answers; with no terminal it refuses, naming the
terminal; typed a wrong one it refuses. A command that is not given its
answer does not hang, and the means says so.
-}
module Cardano.Wallet.Tools.Wallet.TerminalControlSpec (spec) where

import Cardano.Wallet.Tools.Wallet
    ( defaultWalletMount
    , runWallet
    , unavailableChainBackend
    )
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf)
import Support.Chain (capture, captureOut)
import Support.Terminal
import Support.Vault (fixturePath, readPassphraseFixture)
import Support.Wallet (parseWallet)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.TerminalControl: typing at a terminal, and having none"
        $ do
            it "a passphrase typed at the terminal opens the vault" $ do
                passphrase <- BC.unpack <$> readPassphraseFixture "golden/passphrase"
                outcome <-
                    onTerminal [("Vault passphrase", passphrase <> "\n")] addressOfVault
                let (code, out) = outcomeResult outcome
                code `shouldBe` ExitSuccess
                out `shouldSatisfy` isInfixOf "addr_test"
                outcomeTerminal outcome `shouldSatisfy` isInfixOf "Vault passphrase"
            it "a wrong passphrase typed is refused" $ do
                outcome <-
                    onTerminal
                        [("Vault passphrase", "not the passphrase\n")]
                        addressOfVault
                let (code, out) = outcomeResult outcome
                code `shouldBe` ExitFailure 24
                out `shouldBe` ""
            it "with no terminal the command says it cannot read from one" $ do
                (code, out, err) <- withoutTerminal addressOfVaultCaptured
                code `shouldBe` ExitFailure 24
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf "terminal"

addressOfVault :: IO (ExitCode, String)
addressOfVault =
    parseWallet
        [ "address"
        , "--signing-key-vault"
        , fixturePath "golden/cli.vault.age"
        , "--network-magic"
        , "42"
        ]
        >>= \case
            Left refusal -> fail (show refusal)
            Right command ->
                captureOut
                    ( runWallet
                        defaultWalletMount
                        (unavailableChainBackend "no chain here")
                        command
                    )

-- | The same, with both streams captured, for a run that has no terminal.
addressOfVaultCaptured :: IO (ExitCode, String, String)
addressOfVaultCaptured =
    parseWallet
        [ "address"
        , "--signing-key-vault"
        , fixturePath "golden/cli.vault.age"
        , "--network-magic"
        , "42"
        ]
        >>= \case
            Left refusal -> fail (show refusal)
            Right command ->
                capture
                    ( runWallet
                        defaultWalletMount
                        (unavailableChainBackend "no chain here")
                        command
                    )
