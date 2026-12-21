{- |
Module      : Main
Description : A test host that mounts the wallet tree under @wallet@
License     : Apache-2.0

A program that is not a wallet: it has commands of its own, @ping@ and
@key-source@, and mounts the wallet tree under @wallet@. It declares no
wallet command or setting; the tree is the library's, with the mount of
this host, and its own @key-source@ reads the signing key source through
the library's shared settings, so the flag, the variable and the key
of the wallet configuration file reach it as they reach the tree.
-}
module Main (main) where

import Cardano.Wallet.Tools.Wallet
    ( SigningKeySource
    , WalletCommand
    , WalletMount (..)
    , defaultWalletMount
    , runWallet
    , walletChainBackend
    , walletNetwork
    , walletParser
    , walletSettings
    , walletSummary
    , walletVersion
    )
import Cardano.Wallet.Tools.Wallet.Help (runWalletParser)
import Data.Word (Word32)
import OptEnvConf (command, commands)
import System.Exit (exitSuccess, exitWith)

-- | What the host can be asked.
data Action
    = Ping
    | KeySource SigningKeySource
    | Network Word32
    | Wallet WalletCommand

main :: IO ()
main = do
    action <-
        runWalletParser
            walletVersion
            "A host of the wallet commands, with commands of its own"
            ( commands
                [ command "ping" "Answer pong" (pure Ping)
                , command
                    "key-source"
                    "Print the signing key source the shared wallet settings give"
                    (KeySource <$> walletSettings mount)
                , command
                    "network"
                    "Print the network magic the shared wallet settings give"
                    (Network <$> walletNetwork mount)
                , command
                    "wallet"
                    walletSummary
                    (Wallet <$> walletParser mount)
                ]
            )
    case action of
        Ping -> putStrLn "pong" >> exitSuccess
        KeySource source -> print source >> exitSuccess
        Network magic -> print magic >> exitSuccess
        Wallet c -> do
            backend <- walletChainBackend c
            runWallet mount backend c >>= exitWith
  where
    mount =
        defaultWalletMount
            { mountInvocation = "wallet-host-example wallet"
            }
