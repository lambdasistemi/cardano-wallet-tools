{- |
Module      : Cardano.Wallet.Tools.Wallet.Docs
Description : The wallet documentation page, rendered from the tree
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

One Markdown page for the wallet commands, parametrised only by the
invocation prefix. Every help block on it is a help page of the tree as
the program prints it: the page quotes the program, it does not describe
it. Under each page the reference of its settings, which the page does
not carry: the option each sets, its environment variable, its
configuration key and its whole description. The examples and the table
of exit statuses are the tree's own.
-}
module Cardano.Wallet.Tools.Wallet.Docs
    ( walletDocs
    ) where

import Cardano.Wallet.Tools.Wallet
    ( WalletMount (..)
    , defaultWalletMount
    , exitStatuses
    , walletExamples
    , walletNotes
    , walletParser
    , walletSummary
    , walletVersion
    )
import Cardano.Wallet.Tools.Wallet.Help
    ( commandPage
    , overviewPage
    , settingsAbove
    , settingsOf
    , settingsTable
    )
import Data.Text (Text)
import Data.Text qualified as T
import OptEnvConf.Doc
    ( AnyDocs (..)
    , CommandDoc (..)
    , SetDoc
    , parserDocs
    )

-- | The page for an invocation prefix, such as @cwt@.
walletDocs :: String -> Text
walletDocs prefix =
    T.unlines . map T.stripEnd $
        [ "# Wallet commands"
        , ""
        , "Every block is the help page of the command, as the program prints it."
        , "The page lists each option; the environment variables and the"
        , "configuration keys are in the table under it."
        , ""
        , "## Vaults and memory"
        , ""
        , "A program that has taken a vault passphrase writes no core dump"
        , "(the file holding its memory that a crash can leave) from then"
        , "until it ends. When the system refuses the setting that sees to"
        , "it, the program says so in one line on standard error and goes on"
        , "without that protection."
        , ""
        , "The development variable `CWT_PASSPHRASE` is in the process"
        , "from its start: for it this holds only from the moment a command"
        , "starts to open or make a vault, and a crash before that can leave"
        , "it in a core dump."
        , ""
        , "Memory can still be written to swap, so swap should be encrypted"
        , "or off. A key cannot be erased for certain from the memory of"
        , "these programs: it is gone when the program has ended."
        , ""
        , "## `" <> T.pack prefix <> "`"
        , ""
        ]
            <> block
                ( dropVersionRow (overviewPage prefix walletVersion walletSummary docs)
                )
            <> settingsTable (settingsOf docs)
            <> concatMap section (commandsOf [] docs)
            <> statuses
  where
    docs =
        parserDocs
            ( walletParser
                defaultWalletMount{mountInvocation = prefix}
            )
    section (path, doc) =
        let above = settingsAbove docs path
        in  [ "## `" <> T.pack (unwords (prefix : path)) <> "`"
            , ""
            ]
                <> block (commandPage prefix (init' path) above doc)
                <> settingsTable (settingsOf (commandDocs doc) <> above)
                <> examples path
                <> notes path
    init' = reverse . drop 1 . reverse
    notes path =
        concat [[T.pack note, ""] | (p, note) <- walletNotes, p == path]
    examples path =
        case concat [es | (p, es) <- walletExamples prefix, p == path] of
            [] -> []
            es -> ["Example:", ""] <> ["```sh"] <> map T.pack es <> ["```", ""]
    statuses =
        [ "## Exit statuses"
        , ""
        , "| status | meaning |"
        , "|---|---|"
        ]
            <> [ "| " <> T.pack (show n) <> " | " <> T.pack meaning <> " |"
               | (n, meaning) <- exitStatuses
               ]
            <> [""]

{- | A page as a block of text, without the @--version@ row of the overview:
the version is the program's, not the tree's.
-}
block :: Text -> [Text]
block page = ["```text"] <> T.lines page <> ["```", ""]

dropVersionRow :: Text -> Text
dropVersionRow =
    T.unlines
        . filter (not . T.isInfixOf "Output version information")
        . T.lines

-- | Every command of the tree, by the words that name it.
commandsOf
    :: [String]
    -> AnyDocs (Maybe SetDoc)
    -> [([String], CommandDoc (Maybe SetDoc))]
commandsOf path = \case
    AnyDocsCommands _ cs ->
        concat
            [ (path', c) : commandsOf path' (commandDocs c)
            | c <- cs
            , let path' = path <> [commandDocArgument c]
            ]
    AnyDocsAnd ds -> concatMap (commandsOf path) ds
    AnyDocsOr ds -> concatMap (commandsOf path) ds
    AnyDocsSingle _ -> []
