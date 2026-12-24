{- |
Module      : Cardano.Wallet.Tools.Wallet.DocsSpec
Description : The documentation page is the tree's own
License     : Apache-2.0

@docs/wallet.md@ is what the generator renders from the tree for the
prefix @cwt@; a host includes the same page for its own prefix. The
page in the repository must not drift from the generator, and the site
must list it.
-}
module Cardano.Wallet.Tools.Wallet.DocsSpec (spec) where

import Cardano.Wallet.Tools.Wallet
    ( defaultWalletMount
    , exitStatuses
    , walletExamples
    , walletParser
    )
import Cardano.Wallet.Tools.Wallet.Docs (walletDocs)
import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import OptEnvConf.Doc (SetDoc (..))
import Support.Help
    ( acceptedSettings
    , allCommandPaths
    , sectionOf
    , undocumented
    )
import Support.Wallet (Run (..), viaCwt)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec = describe "Cardano.Wallet.Tools.Wallet.Docs: the documentation page" $ do
    it "docs/wallet.md is the page the generator renders for cwt" $ do
        committed <- TIO.readFile "docs/wallet.md"
        committed `shouldBe` walletDocs "cwt"
    it
        "no usage line and no example of a page for another prefix invokes cwt"
        $ do
            let prefix = "singular wallet"
                pageLines = lines (T.unpack (walletDocs prefix))
                usages = [l | l <- pageLines, "Usage: " `isPrefixOf` l]
                examples = concatMap snd (walletExamples prefix)
                -- the lines inside the blocks that show a shell command
                shellLines = inBlocks "```sh" pageLines
            usages `shouldSatisfy` (not . null)
            forM_ usages $ \l ->
                l `shouldSatisfy` isPrefixOf ("Usage: " <> prefix)
            shellLines `shouldMatchList` examples
            forM_ shellLines $ \l ->
                l `shouldSatisfy` isPrefixOf (prefix <> " ")
            -- the canonical names are the wallet's own and stay as they are
            T.unpack (walletDocs prefix)
                `shouldSatisfy` isInfixOf "CWT_CONFIG_FILE"
    it "the page carries no version row" $
        T.unpack (walletDocs "cwt")
            `shouldSatisfy` (not . isInfixOf "Output version information")
    it "the page carries no build identity" $
        let page = T.unpack (walletDocs "cwt")
        in  do
                page `shouldSatisfy` (not . null)
                page `shouldSatisfy` (not . isInfixOf "(commit")
    it "every command has a section" $ do
        let page = T.unpack (walletDocs "cwt")
        mapM_
            (\name -> page `shouldSatisfy` isInfixOf ("## `" <> name <> "`"))
            [ "cwt seal"
            , "cwt sign-tx"
            , "cwt bundle check"
            , "cwt create"
            , "cwt address"
            , "cwt sign"
            , "cwt submit"
            , "cwt send"
            , "cwt context init"
            , "cwt context pin"
            , "cwt context vault"
            , "cwt context status"
            , "cwt context commit"
            ]
    it "lists the exit statuses of the tree, one row each" $ do
        let page = T.unpack (walletDocs "cwt")
        map fst exitStatuses
            `shouldSatisfy` ( \statuses ->
                                all
                                    (`elem` statuses)
                                    [0, 1, 10, 11, 12, 13, 15, 20, 21, 22, 23, 24, 25, 27, 29]
                            )
        forM_ exitStatuses $ \(status, meaning) ->
            page
                `shouldSatisfy` isInfixOf ("| " <> show status <> " | " <> meaning <> " |")
    it "shows an example of each command, with the prefix of the page" $
        forM_ ["cwt", "singular wallet"] $ \prefix -> do
            let page = T.unpack (walletDocs prefix)
                examples = walletExamples prefix
            map fst examples
                `shouldMatchList` [ ["seal"]
                                  , ["sign-tx"]
                                  , ["bundle", "check"]
                                  , ["create"]
                                  , ["address"]
                                  , ["sign"]
                                  , ["submit"]
                                  , ["send"]
                                  , ["context", "init"]
                                  , ["context", "pin"]
                                  , ["context", "vault"]
                                  , ["context", "commit"]
                                  ]
            forM_ (concatMap snd examples) $ \line -> do
                line `shouldSatisfy` isPrefixOf (prefix <> " ")
                page `shouldSatisfy` isInfixOf line
    it
        "the section of submit shows the summary and the JSON receipt, and says when each is printed"
        $ do
            page <- TIO.readFile "docs/wallet.md"
            let section =
                    takeWhile (/= "## `cwt send`")
                        . dropWhile (/= "## `cwt submit`")
                        $ lines (T.unpack page)
                prose = [l | l <- section, not (null l), take 1 l /= "|"]
            -- a sample of each, in a block of its own
            section `shouldSatisfy` any (isPrefixOf "outcome: ")
            section `shouldSatisfy` any (isPrefixOf "bundle: ")
            section `shouldSatisfy` any (isPrefixOf "transaction ")
            section `shouldSatisfy` elem "```json"
            section `shouldSatisfy` any (isPrefixOf "{\"bundleHash\":\"")
            -- and the words that say when
            prose
                `shouldSatisfy` any
                    (\l -> "terminal" `isInfixOf` l && "summary" `isInfixOf` l)
            prose
                `shouldSatisfy` any
                    (\l -> "not a terminal" `isInfixOf` l && "JSON" `isInfixOf` l)
            prose
                `shouldSatisfy` any
                    (\l -> "--json" `isInfixOf` l && "terminal" `isInfixOf` l)
            prose
                `shouldSatisfy` any
                    ( \l ->
                        "could not be completed" `isInfixOf` l
                            && "JSON receipt at a terminal too" `isInfixOf` l
                    )
    it "the site lists the page" $ do
        nav <- readFile "mkdocs.yml"
        nav `shouldSatisfy` isInfixOf "wallet.md"
        nav `shouldSatisfy` isInfixOf "context.md"
    envConfigDocumented
    helpPageShown

-- | The lines inside the blocks that open with the given fence.
inBlocks :: String -> [String] -> [String]
inBlocks fence = go
  where
    go [] = []
    go (l : rest)
        | l == fence =
            let (block, remaining) = break (== "```") rest
            in  block <> go (drop 1 remaining)
        | otherwise = go rest

-- * env-config-documented

{- | Every environment variable and configuration key of a command is
documented in its section of @docs/wallet.md@, on one row with the option it
sets. The settings are the parser's.
-}
envConfigDocumented :: Spec
envConfigDocumented = describe "env-config-documented" $ do
    let tree = walletParser defaultWalletMount
    forM_ (allCommandPaths tree) $ \path ->
        it
            ( "the section of "
                <> unwords ("cwt" : path)
                <> " gives each variable and key with its option"
            )
            $ do
                committed <- readFile "docs/wallet.md"
                let section = sectionOf "cwt" path (lines committed)
                section `shouldSatisfy` (not . null)
                undocumented (acceptedSettings tree path) section `shouldBe` []
    it "the tree has settings read from the environment and from the file" $ do
        let settings = concatMap (acceptedSettings tree) (allCommandPaths tree)
        settings `shouldSatisfy` any (isJust . setDocEnvVars)
        settings `shouldSatisfy` any (isJust . setDocConfKeys)
    it "the check objects to a section that lacks the row of a setting" $ do
        committed <- readFile "docs/wallet.md"
        let settings = acceptedSettings tree ["sign"]
            section = sectionOf "cwt" ["sign"] (lines committed)
            without = filter (not . isInfixOf "CWT_BUNDLE") section
        undocumented settings without `shouldSatisfy` (not . null)
        undocumented settings [] `shouldSatisfy` (not . null)
    it
        "a row that names --network-magic but not the key network-magic is refused for the key"
        $ do
            committed <- readFile "docs/wallet.md"
            let settings = acceptedSettings tree ["sign"]
                section = sectionOf "cwt" ["sign"] (lines committed)
                without = map (dropCell "| `network-magic` |") section
            without `shouldNotBe` section
            undocumented settings without
                `shouldBe` ["--network-magic N CWT_NETWORK_MAGIC"]
    it
        "a row that names CWT_SIGNING_KEY_VAULT but not CWT_SIGNING_KEY is refused for the variable"
        $ do
            committed <- readFile "docs/wallet.md"
            let settings = acceptedSettings tree ["sign"]
                section = sectionOf "cwt" ["sign"] (lines committed)
                without = map (dropCell "| `CWT_SIGNING_KEY` |") section
            without `shouldNotBe` section
            undocumented settings without
                `shouldBe` ["--signing-key FILE CWT_SIGNING_KEY"]

-- * docs

{- | The page of a command in the documentation is the page the program
prints, and it is in view at once.
-}
helpPageShown :: Spec
helpPageShown = describe "docs: a help page as a user sees it" $
    forM_ [["sign"], ["send"], ["submit"]] $ \path ->
        it
            ("the block of cwt " <> unwords path <> " is its page, in 24 lines")
            $ do
                committed <- readFile "docs/wallet.md"
                run <- viaCwt (path <> ["--help"]) ""
                runExit run `shouldBe` ExitSuccess
                let block = inBlocks "```text" (sectionOf "cwt" path (lines committed))
                block `shouldBe` lines (runOut run)
                length block `shouldSatisfy` (<= 24)

-- | A line with the named cell and its bar replaced by an empty cell.
dropCell :: String -> String -> String
dropCell cell = T.unpack . T.replace (T.pack cell) (T.pack "| - |") . T.pack
