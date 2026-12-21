{- |
Module      : Cardano.Wallet.Tools.Wallet.Help
Description : The help of every command, one line per option
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The page of @--help@ is in view at once: the usage, what the command is
for, each option on one line, and the commands below it. Everything on it
is read from the parser's own documentation, so a setting or a command
added to the parser appears without a line written here. The environment
variables and configuration keys are not on the page: the
documentation gives them, with the option each sets, in 'settingsTable'.

'runWalletParser' answers @-h@ and @--help@ with these pages and hands every
other invocation to the library's @runParser@, which parses, refuses and
completes as it always did.
-}
module Cardano.Wallet.Tools.Wallet.Help
    ( -- * Running a parser
      runWalletParser

      -- * The pages
    , overviewPage
    , commandPage
    , summaryOf
    , settingsOf
    , settingsAbove

      -- * The reference of the settings
    , settingsTable
    ) where

import Data.Foldable (toList)
import Data.List (intercalate, isInfixOf, isSuffixOf)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Version (Version, showVersion)
import OptEnvConf
    ( Parser
    , runHelpParser
    , runParser
    )
import OptEnvConf.Args (parseArgs, renderDashed)
import OptEnvConf.Doc
    ( AnyDocs (..)
    , CommandDoc (..)
    , SetDoc (..)
    , docsToOptDocs
    , parserDocs
    , renderShortOptDocs
    )
import OptEnvConf.Error (renderErrors)
import OptEnvConf.Terminal (getTerminalCapabilitiesFromHandle)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure, exitSuccess)
import System.IO (stderr)
import Text.Colour
    ( TerminalCapabilities (..)
    , hPutChunksLocaleWith
    , renderChunksText
    )

{- | Run a parser as @runParser@ does, except that @-h@ and @--help@ print
the page of the command they name, in one screen.
-}
runWalletParser :: Version -> String -> Parser a -> IO a
runWalletParser version description parser = do
    args <- getArgs
    case helpRequested args of
        Nothing -> runParser version description parser
        Just rest -> do
            program <- getProgName
            found <- runHelpParser Nothing (parseArgs rest) parser
            case found of
                Left errors -> do
                    capabilities <- getTerminalCapabilitiesFromHandle stderr
                    hPutChunksLocaleWith capabilities stderr (renderErrors errors)
                    exitFailure
                Right Nothing -> do
                    putStr . T.unpack $
                        overviewPage
                            program
                            version
                            description
                            (parserDocs parser)
                    exitSuccess
                Right (Just (path, command)) -> do
                    let above =
                            settingsAbove
                                (parserDocs parser)
                                (path <> [commandDocArgument command])
                    putStr . T.unpack $ commandPage program path above command
                    exitSuccess

{- | The arguments without the first @--help@, or without the first @-h@,
when one is there, as the library reads them; none when a debugging
flag of the library is on, which the library answers itself.
-}
helpRequested :: [String] -> Maybe [String]
helpRequested args
    | "--debug-optparse" `elem` args = Nothing
    | otherwise = case without "--help" args of
        Just rest -> Just rest
        Nothing -> without "-h" args
  where
    without flag = \case
        [] -> Nothing
        x : xs
            | x == flag -> Just xs
            | otherwise -> (x :) <$> without flag xs

-- | The page of the program: its own options and its commands.
overviewPage
    :: String
    -- ^ the name of the program
    -> Version
    -> String
    -- ^ what the program is for
    -> AnyDocs (Maybe SetDoc)
    -> Text
overviewPage program version description docs =
    page program [] [versionRow] description docs (settingsOf docs)
  where
    versionRow =
        ( "--version"
        , "Output version information: " <> showVersion version
        )

{- | The page of a command, given the words that lead to it, the settings
declared above it, which it accepts too, and what the library knows of it.
-}
commandPage
    :: String
    -> [String]
    -> [SetDoc]
    -> CommandDoc (Maybe SetDoc)
    -> Text
commandPage program path above command =
    page
        program
        (path <> [commandDocArgument command])
        []
        (commandDocHelp command)
        (commandDocs command)
        (settingsOf (commandDocs command) <> above)

-- | The page: usage, purpose, options, commands, where the rest is.
page
    :: String
    -> [String]
    -> [(String, String)]
    -> String
    -> AnyDocs (Maybe SetDoc)
    -> [SetDoc]
    -> Text
page program path extra description docs settings =
    T.unlines . map (T.stripEnd . T.pack) . concat $
        [ ["Usage: " <> usage]
        , [""]
        , [description]
        , [""]
        , ["Options:"]
        , table (("-h, --help", "Show this help text") : extra <> rows)
        , concat
            [ [[], "Commands:"] <> table commandRows
            | not (null commandRows)
            ]
        , concat
            [ [[], "Variables and configuration keys: " <> referenceUrl]
            | any hasEnvironmentOrKey settings
            ]
        ]
  where
    usage =
        T.unpack
            . T.strip
            . renderChunksText WithoutColours
            $ renderShortOptDocs
                (unwords (program : path))
                (docsToOptDocs docs)
    rows = mapMaybe optionRow settings
    commandRows =
        [ (commandDocArgument c, commandDocHelp c)
        | c <- commandsOf docs
        ]

-- | Rows of two columns, the second aligned, two spaces after the widest first.
table :: [(String, String)] -> [String]
table rows =
    [ "  " <> pad first <> "  " <> second
    | (first, second) <- rows
    ]
  where
    width = maximum (0 : map (length . fst) rows)
    pad s = s <> replicate (width - length s) ' '

-- | Where the variables and the keys of every command are given.
referenceUrl :: String
referenceUrl = "https://lambdasistemi.github.io/cardano-wallet-tools/wallet/"

hasEnvironmentOrKey :: SetDoc -> Bool
hasEnvironmentOrKey s =
    isJust (setDocEnvVars s) || isJust (setDocConfKeys s)

{- | What a person types for a setting, and its one-line description; none
for a setting that no command line reaches.
-}
optionRow :: SetDoc -> Maybe (String, String)
optionRow s
    | not (reachable s) = Nothing
    | otherwise = Just (spelled s, description)
  where
    summary = summaryOf (fromMaybe "" (setDocHelp s))
    description =
        unwords
            ( [summary]
                <> [ "(default: " <> d <> ")"
                   | Just d <- [setDocDefault s]
                   , not (d `isInfixOf` summary)
                   ]
                <> ["(example: " <> e <> ")" | e <- setDocExamples s]
            )

reachable :: SetDoc -> Bool
reachable s =
    setDocTryArgument s || setDocTrySwitch s || setDocTryOption s

-- | The flags of a setting then its metavariable: @--out DIR@, @FILE@.
spelled :: SetDoc -> String
spelled s =
    unwords $
        [ intercalate ", " (map renderDashed (setDocDasheds s))
        | not (null (setDocDasheds s))
        ]
            <> toList (setDocMetavar s)

{- | The first clause of a help text: up to the first semicolon or the first
full stop that ends a sentence.
-}
summaryOf :: String -> String
summaryOf = trim . go
  where
    go [] = []
    go (';' : _) = []
    go ('.' : ' ' : _) = []
    go (c : rest) = c : go rest
    trim = T.unpack . T.strip . T.pack

-- | The settings of one level of the documentation, in order.
settingsOf :: AnyDocs (Maybe SetDoc) -> [SetDoc]
settingsOf = \case
    AnyDocsCommands _ _ -> []
    AnyDocsAnd ds -> concatMap settingsOf ds
    AnyDocsOr ds -> concatMap settingsOf ds
    AnyDocsSingle Nothing -> []
    AnyDocsSingle (Just s) -> [s]

-- | The commands one level below.
commandsOf :: AnyDocs (Maybe SetDoc) -> [CommandDoc (Maybe SetDoc)]
commandsOf = \case
    AnyDocsCommands _ cs -> cs
    AnyDocsAnd ds -> concatMap commandsOf ds
    AnyDocsOr ds -> concatMap commandsOf ds
    AnyDocsSingle _ -> []

{- | The reference of the settings of a command, as the lines of a Markdown
table: the option each sets, its variables, its configuration keys and the
whole help text. A setting no flag reaches has a row too, for its variable.
-}
settingsTable :: [SetDoc] -> [Text]
settingsTable = \case
    [] -> []
    settings ->
        map
            T.pack
            ( [ "| option | environment variable | configuration key | description |"
              , "|---|---|---|---|"
              ]
                <> map row settings
                <> [""]
            )
  where
    row s =
        "| "
            <> intercalate
                " | "
                [ cell (option s)
                , cell (names (maybe [] NE.toList (setDocEnvVars s)))
                , cell
                    ( names
                        [ intercalate "." (NE.toList key)
                        | (key, _) <- maybe [] NE.toList (setDocConfKeys s)
                        ]
                    )
                , escape (fullHelp s)
                ]
            <> " |"
    option s
        | reachable s = "`" <> spelled s <> "`"
        | otherwise = ""
    names = intercalate ", " . map (\n -> "`" <> n <> "`")
    cell "" = "-"
    cell t = t
    fullHelp s =
        unwords $
            map (sentence s) (toList (setDocHelp s))
                <> ["Default: " <> d <> "." | Just d <- [setDocDefault s]]
                <> ["Example: " <> e <> "." | e <- setDocExamples s]
    sentence s t
        | null (setDocExamples s) && null (setDocDefault s) = t
        | "." `isSuffixOf` t = t
        | otherwise = t <> "."
    escape = concatMap (one . newline)
    newline '\n' = ' '
    newline c = c
    one '|' = "\\|"
    one c = [c]

{- | The settings a command accepts that are declared above it: those of the
program and of each command on the way to it, not its own. The words are the
commands that lead to the command, the command itself last.
-}
settingsAbove :: AnyDocs (Maybe SetDoc) -> [String] -> [SetDoc]
settingsAbove docs = \case
    [] -> []
    word : rest ->
        settingsOf docs
            <> concat
                [ settingsAbove (commandDocs c) rest
                | c <- commandsOf docs
                , commandDocArgument c == word
                ]
