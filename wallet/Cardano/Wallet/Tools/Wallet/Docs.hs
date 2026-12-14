{- |
Module      : Cardano.Wallet.Tools.Wallet.Docs
Description : The wallet documentation page, rendered from the tree
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

One Markdown page for the wallet commands, parametrised only by the
invocation prefix. Every help block on it is a help page of the tree as
@opt-env-conf@ renders it, without colour: the page quotes the program,
it does not describe it. The examples and the table of exit statuses are
the tree's own.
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
    )
import Data.Text (Text)
import Data.Text qualified as T
import Data.Version (makeVersion)
import OptEnvConf.Doc
    ( AnyDocs (..)
    , CommandDoc (..)
    , SetDoc
    , parserDocs
    , renderCommandHelpPage
    , renderHelpPage
    )
import Text.Colour
    ( Chunk
    , TerminalCapabilities (..)
    , renderChunksText
    )

-- | The page for an invocation prefix, such as @cwt@.
walletDocs :: String -> Text
walletDocs prefix =
    T.unlines . map T.stripEnd $
        [ "# Wallet commands"
        , ""
        , "Every block is the help page of the command, as the program prints it."
        , ""
        , "## `" <> T.pack prefix <> "`"
        , ""
        ]
            <> block
                [ renderHelpPage
                    prefix
                    (makeVersion [])
                    walletSummary
                    docs
                ]
            <> concatMap section (commandsOf [] docs)
            <> statuses
  where
    docs =
        parserDocs
            ( walletParser
                defaultWalletMount{mountInvocation = prefix}
            )
    section (path, doc) =
        [ "## `" <> T.pack (unwords (prefix : path)) <> "`"
        , ""
        ]
            <> block [renderCommandHelpPage prefix (init' path) doc]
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

{- | Pages as a block of text, without the @--version@ row of the overview:
the version is the program's, not the tree's.
-}
block :: [[Chunk]] -> [Text]
block pages =
    ["```text"]
        <> dropVersionRow
            (T.lines (T.concat (map (renderChunksText WithoutColours) pages)))
        <> ["```", ""]
  where
    dropVersionRow = \case
        row : _ : "" : rest
            | "Output version information" `T.isInfixOf` row ->
                dropVersionRow rest
        l : rest -> l : dropVersionRow rest
        [] -> []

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
