{- |
Module      : Main
Description : cwt: the wallet command tree, at top level
License     : Apache-2.0

The program is the library's tree run by @opt-env-conf@. It declares no
command and no setting of its own.
-}
module Main (main) where

import Cardano.Wallet.Tools.Wallet
    ( defaultWalletMount
    , runWallet
    , walletParser
    , walletSummary
    , walletVersion
    )
import OptEnvConf (runParser)
import System.Exit (exitWith)

main :: IO ()
main =
    runParser
        walletVersion
        walletSummary
        (walletParser defaultWalletMount)
        >>= runWallet defaultWalletMount
        >>= exitWith
