{- |
Module      : Main
Description : cwt: the wallet command tree, at top level
License     : Apache-2.0

The program is the library's tree run by @opt-env-conf@, with the chain
backend the library builds from the provider settings of the command. It
declares no command and no setting of its own.
-}
module Main (main) where

import Cardano.Wallet.Tools.Wallet
    ( defaultWalletMount
    , runWallet
    , walletChainBackend
    , walletParser
    , walletSummary
    , walletVersion
    )
import Cardano.Wallet.Tools.Wallet.Help (runWalletParser)
import System.Exit (exitWith)

main :: IO ()
main = do
    command <-
        runWalletParser
            walletVersion
            walletSummary
            (walletParser defaultWalletMount)
    backend <- walletChainBackend command
    runWallet defaultWalletMount backend command >>= exitWith
