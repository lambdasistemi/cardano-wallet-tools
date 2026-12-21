{- |
Module      : Support.Help
Description : What a page and the documentation must say of the tree's settings
License     : Apache-2.0

The settings of every command are read from the parser, not typed in a
spec. A page must list each option a command accepts, on one line with its
metavariable and its description; the documentation must give each
environment variable and configuration key together with the option it
sets. Both checks are pure functions of the settings and the text, so a
control can feed them a text with one entry removed and see them object.
-}
module Support.Help
    ( -- * The commands of the tree
      allCommandPaths

      -- * One page
    , acceptedSettings
    , unlistedOnPage

      -- * The documentation
    , sectionOf
    , undocumented
    ) where

import Cardano.Wallet.Tools.Wallet.Help (summaryOf)
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isJust)
import OptEnvConf (Parser)
import OptEnvConf.Args (renderDashed)
import OptEnvConf.Doc
    ( AnyDocs (..)
    , CommandDoc (..)
    , SetDoc (..)
    , parserDocs
    )
import Support.Wallet (settingsOfPath)

{- | Every command the parser declares, the intermediate ones too, and the
root: @[]@, @["bundle"]@, @["bundle", "check"]@.
-}
allCommandPaths :: Parser a -> [[String]]
allCommandPaths = ([] :) . go [] . parserDocs
  where
    go :: [String] -> AnyDocs a -> [[String]]
    go path = \case
        AnyDocsCommands _ commands' ->
            concat
                [ path' : go path' (commandDocs command')
                | command' <- commands'
                , let path' = path <> [commandDocArgument command']
                ]
        AnyDocsAnd docs -> concatMap (go path) docs
        AnyDocsOr docs -> concatMap (go path) docs
        AnyDocsSingle _ -> []

{- | The settings a command accepts: its own and those of every level above
it, such as the wallet configuration file of the program. Read from the
parser by the walk of 'settingsOfPath', not from what a page selects.
-}
acceptedSettings :: Parser a -> [String] -> [SetDoc]
acceptedSettings tree path =
    concat [settingsOfPath (take n path) tree | n <- [0 .. length path]]

{- | The settings of a command that a person can pass on the command line
and that its page therefore lists, with no line of the page that says each
one. The line of a setting begins with its own flag, or with its
metavariable for an argument, as a whole word; the other flags, the
metavariable, the first clause of its description and its default are on
the same line. A flag that is the beginning of another flag, as
@--signing-key@ of @--signing-key-vault@, is not that other flag. A setting
read only from the environment has no line.
-}
unlistedOnPage :: [SetDoc] -> [String] -> [String]
unlistedOnPage settings page =
    [ label s
    | s <- settings
    , passedOnTheCommandLine s
    , not (any (carries s) page)
    ]
  where
    carries s line =
        let flags = map renderDashed (setDocDasheds s)
            wordsOfLine = map (filter (/= ',')) (words line)
            first = take 1 wordsOfLine
        in  ( if null flags
                then first == toList (setDocMetavar s)
                else all (`elem` wordsOfLine) flags && any (`elem` flags) first
            )
                && all (`elem` wordsOfLine) (toList (setDocMetavar s))
                && all (`isInfixOf` line) (toList (summaryOf <$> setDocHelp s))
                && all (`isInfixOf` line) (toList (setDocDefault s))
                && all ((`isInfixOf` line) . ("example: " <>)) (setDocExamples s)

passedOnTheCommandLine :: SetDoc -> Bool
passedOnTheCommandLine s =
    setDocTryArgument s
        || setDocTrySwitch s
        || setDocTryOption s

{- | The lines of the section that documents a command: from its heading,
@## `cwt sign`@, to the next heading.
-}
sectionOf :: String -> [String] -> [String] -> [String]
sectionOf prefix path =
    takeWhile (not . isPrefixOf "## ")
        . drop 1
        . dropWhile (/= heading)
  where
    heading = "## `" <> unwords (prefix : path) <> "`"

{- | The settings read from the environment or from the configuration file
that no row of the section gives with the option they set. A row has four
cells: the option, the variables, the keys and the description. The flags
(or the argument) are whole words of the first cell, each variable is a whole
item of the second and each key a whole item of the third: the name of an
option cannot stand for a key, nor a longer variable for a shorter one.
-}
undocumented :: [SetDoc] -> [String] -> [String]
undocumented settings section =
    [ label s
    | s <- settings
    , readFromEnvironmentOrFile s
    , not (any (rowOf s) section)
    ]
  where
    rowOf s line = case cellsOf line of
        [option, variables, keys, _description] ->
            all
                (`elem` words (unticked option))
                ( map renderDashed (setDocDasheds s)
                    <> [m | setDocTryArgument s, m <- toList (setDocMetavar s)]
                )
                && all
                    (`elem` itemsOf variables)
                    (toList (foldMap NE.toList (setDocEnvVars s)))
                && all
                    (`elem` itemsOf keys)
                    [ dotted key
                    | (key, _) <- toList (foldMap NE.toList (setDocConfKeys s))
                    ]
        _ -> False
    dotted = foldr1 (\a b -> a <> "." <> b) . NE.toList

-- | The cells of a row of a Markdown table; nothing for another line.
cellsOf :: String -> [String]
cellsOf line
    | "| " `isPrefixOf` line && " |" `isSuffixOf` line =
        splitOn " | " (drop 2 (take (length line - 2) line))
    | otherwise = []
  where
    splitOn sep text = case breakOn sep text of
        (before, Nothing) -> [before]
        (before, Just rest) -> before : splitOn sep rest
    breakOn sep text
        | null text = ("", Nothing)
        | sep `isPrefixOf` text = ("", Just (drop (length sep) text))
        | otherwise =
            let (before, rest) = breakOn sep (drop 1 text)
            in  (take 1 text <> before, rest)

-- | The items of a cell that lists names: @`A`, `B`@.
itemsOf :: String -> [String]
itemsOf = map unticked . splitItems
  where
    splitItems text = case breakItem text of
        (before, Nothing) -> [before]
        (before, Just rest) -> before : splitItems rest
    breakItem text
        | null text = ("", Nothing)
        | ", " `isPrefixOf` text = ("", Just (drop 2 text))
        | otherwise =
            let (before, rest) = breakItem (drop 1 text)
            in  (take 1 text <> before, rest)

unticked :: String -> String
unticked = filter (/= '`')

readFromEnvironmentOrFile :: SetDoc -> Bool
readFromEnvironmentOrFile s =
    isJust (setDocEnvVars s)
        || isJust (setDocConfKeys s)

-- | How a setting is named in a failure: its flags, its metavariable, its variables.
label :: SetDoc -> String
label s =
    unwords
        ( map renderDashed (setDocDasheds s)
            <> toList (setDocMetavar s)
            <> toList (foldMap NE.toList (setDocEnvVars s))
        )
