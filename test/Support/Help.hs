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
    , unlistedOnPage

      -- * The documentation
    , sectionOf
    , undocumented
    ) where

import Cardano.Wallet.Tools.Wallet.Help (summaryOf)
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf)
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

{- | The settings of a command that a person can pass on the command line
and that its page therefore lists, with no line of the page that says each
one: its flags, its metavariable, its description and its default, all on
the one line. A setting read only from the environment has no line.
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
        all
            (`isInfixOf` line)
            ( map renderDashed (setDocDasheds s)
                <> toList (setDocMetavar s)
                <> toList (summaryOf <$> setDocHelp s)
                <> toList (setDocDefault s)
            )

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
that no line of the section gives together with the option they set: the
flags (or the argument), every variable, every key.
-}
undocumented :: [SetDoc] -> [String] -> [String]
undocumented settings section =
    [ label s
    | s <- settings
    , readFromEnvironmentOrFile s
    , not (any (rowOf s) section)
    ]
  where
    rowOf s line =
        all
            (`isInfixOf` line)
            ( map renderDashed (setDocDasheds s)
                <> [m | setDocTryArgument s, m <- toList (setDocMetavar s)]
                <> toList (foldMap NE.toList (setDocEnvVars s))
                <> [ dotted key
                   | (key, _) <- toList (foldMap NE.toList (setDocConfKeys s))
                   ]
            )
    dotted = foldr1 (\a b -> a <> "." <> b) . NE.toList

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
