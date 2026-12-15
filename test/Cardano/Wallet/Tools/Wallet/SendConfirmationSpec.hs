{- |
Module      : Cardano.Wallet.Tools.Wallet.SendConfirmationSpec
Description : send shows what leaves the wallet and asks before it signs
License     : Apache-2.0

Before anything is signed or a bundle is written, standard error shows
what the payment does: each recipient's actual ada and tokens with the
raised amounts next to what was asked, the fee, the change and the
total leaving the wallet. The person confirms on the terminal, unless
the command is told to go on; with no terminal and no such flag it
refuses, and it never waits for ever. With a vault, the vault is opened
first, its passphrase read once, to learn the wallet's address, and a
declined confirmation signs nothing.

The question is asked on the terminal of the process, and standard
error is that terminal, so each of these runs the command in a process
of its own whose terminal is answered by the spec as a person would: an
answer is typed only after the text that asks for it has been shown.
What the terminal showed, in order, is what the specs read the order
from: see "Support.Terminal".
-}
module Cardano.Wallet.Tools.Wallet.SendConfirmationSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Payment (paymentSummary)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.Ledger (hexOf, identityOf, txFromCbor)
import Support.Payment (payee, renderAddress)
import Support.Send
import Support.Terminal
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendConfirmation: what leaves the wallet is shown, and confirmed"
        $ do
            summary
            confirmation
            noTerminal

recipient :: String
recipient =
    recipientText (ask payee 100000 [((0, 0), 2)])

-- the vault of the world: its passphrase is asked on the terminal
vaultLine :: World -> [String]
vaultLine world =
    [ "send"
    , "--to"
    , recipient
    , "--signing-key-vault"
    , worldVault world
    ]
        <> providerArguments

keyLine :: World -> [String]
keyLine world =
    ["send", "--to", recipient, "--signing-key", worldKeyFile world]
        <> providerArguments

wanted :: [Ask]
wanted = [ask payee 100000 [((0, 0), 2)]]

summaryLines :: World -> IO [String]
summaryLines world =
    case expectedPayment (worldHoldings world) wanted of
        Right payment -> pure (map T.unpack (paymentSummary payment))
        Left refusal -> fail ("the library builds no payment: " <> show refusal)

-- what the terminal asks the passphrase with, and the question
passphraseAsk, questionAsk :: String
passphraseAsk = "Vault passphrase"
questionAsk = "[y/N]"

summary :: Spec
summary =
    describe "the summary" $ do
        it
            "shows each recipient, the raise, the fee, the change and the total, on standard error"
            $ withWorld defaultHoldings id
            $ \world -> do
                (code, out, err) <- runTree world (keyLine world <> ["--yes"])
                code `shouldBe` ExitSuccess
                out `shouldSatisfy` (not . isInfixOf "send ")
                lines' <- summaryLines world
                length lines' `shouldSatisfy` (>= 4)
                lines' `shouldSatisfy` all (`isInfixOf` err)
                err
                    `shouldSatisfy` isInfixOf "raised to the minimum the ledger requires"
                err `shouldSatisfy` isInfixOf (T.unpack (renderAddress payee))
        it
            "is shown after the vault is opened and before the question is asked, whatever the answer"
            $ forM_ ["y", "n"]
            $ \answer ->
                withWorld defaultHoldings id $ \world -> do
                    outcome <-
                        onTerminal
                            [ (passphraseAsk, worldPassphrase world <> "\n")
                            , (questionAsk, answer <> "\n")
                            ]
                            (runTreeTerminal world [] (vaultLine world))
                    lines' <- summaryLines world
                    inOrder
                        (outcomeTerminal outcome)
                        ([passphraseAsk, "signing with vault"] <> lines' <> [questionAsk])
        it "is shown before the question when a key file is the signer" $
            withWorld defaultHoldings id $ \world -> do
                outcome <-
                    onTerminal
                        [(questionAsk, "n\n")]
                        (runTreeTerminal world [] (keyLine world))
                lines' <- summaryLines world
                inOrder (outcomeTerminal outcome) (lines' <> [questionAsk])

confirmation :: Spec
confirmation =
    describe "the question" $ do
        it "reads the passphrase once, then the answer: yes sends the payment" $
            withWorld defaultHoldings id $ \world -> do
                outcome <-
                    onTerminal
                        [ (passphraseAsk, worldPassphrase world <> "\n")
                        , (questionAsk, "y\n")
                        ]
                        (runTreeTerminal world [] (vaultLine world))
                let ((code, out), sent) = outcomeResult outcome
                code `shouldBe` ExitSuccess
                map (hexOf . identityOf . txFromCbor) sent `shouldBe` lines out
                length sent `shouldBe` 1
                -- the passphrase was asked for once
                length (positions passphraseAsk (outcomeTerminal outcome))
                    `shouldBe` 1
        it "answers of yes in capitals, or the whole word, send as well" $
            forM_ ["Y", "yes", "YES"] $ \answer ->
                withWorld defaultHoldings id $ \world -> do
                    outcome <-
                        onTerminal
                            [(questionAsk, answer <> "\n")]
                            (runTreeTerminal world [] (keyLine world))
                    let ((code, _), sent) = outcomeResult outcome
                    code `shouldBe` ExitSuccess
                    length sent `shouldBe` 1
        it
            "a no declines: the summary was shown, nothing is sent, the status is the one of send"
            $ withWorld defaultHoldings id
            $ \world -> do
                outcome <-
                    onTerminal
                        [ (passphraseAsk, worldPassphrase world <> "\n")
                        , (questionAsk, "n\n")
                        ]
                        (runTreeTerminal world [] (vaultLine world))
                let ((code, out), sent) = outcomeResult outcome
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                sent `shouldBe` []
                outcomeTerminal outcome `shouldSatisfy` isInfixOf "declined"
                outcomeTerminal outcome `shouldSatisfy` isInfixOf "Sign and send"
        it "an empty answer, or anything but yes, declines" $
            forM_ ["", "maybe", "yep", "no"] $ \answer ->
                withWorld defaultHoldings id $ \world -> do
                    outcome <-
                        onTerminal
                            [(questionAsk, answer <> "\n")]
                            (runTreeTerminal world [] (keyLine world))
                    let ((code, _), sent) = outcomeResult outcome
                    code `shouldBe` ExitFailure 27
                    sent `shouldBe` []

noTerminal :: Spec
noTerminal =
    describe "with no terminal to ask on" $ do
        it
            "refuses, shows what would have left, says to go on with --yes, and sends nothing"
            $ withWorld defaultHoldings id
            $ \world -> do
                ((code, out, err), sent) <-
                    withoutTerminal (runTreeSeen world [] (keyLine world))
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                sent `shouldBe` []
                err `shouldSatisfy` isInfixOf "no terminal"
                err `shouldSatisfy` isInfixOf "--yes"
                lines' <- summaryLines world
                lines' `shouldSatisfy` all (`isInfixOf` err)
        it "goes on when told to, and asks nothing" $
            withWorld defaultHoldings id $ \world -> do
                ((code, out, err), sent) <-
                    withoutTerminal
                        (runTreeSeen world [] (keyLine world <> ["--yes"]))
                (code, err) `shouldBe` (ExitSuccess, err)
                length sent `shouldBe` 1
                lines out
                    `shouldBe` map (hexOf . identityOf . txFromCbor) sent
