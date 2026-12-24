{- |
Module      : Cardano.Wallet.Tools.Wallet.ContextDocsSpec
Description : The page on the context layer is the program's
License     : Apache-2.0

The @context.json@ example of @docs\/context.md@ is read by the program,
and the session the page shows is run and compared with what the program
prints. The page writes the paths of one home, @\/home\/me@, and stands
@sha256:\<identity of the layer\>@ for the identity of the layer, which
depends on where the pinned directories are.
-}
module Cardano.Wallet.Tools.Wallet.ContextDocsSpec (spec) where

import Control.Monad (foldM_, forM_, void)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Support.Context
import Support.Offline (writeVaultOf)
import Support.SignView (treasuryBundleFile)
import Support.Wallet (Run (..))
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

page :: FilePath
page = "docs/context.md"

spec :: Spec
spec = describe "Cardano.Wallet.Tools.Wallet: the page on the context layer" $ do
    it "page-is-checked: the context.json example is read by the program" $ do
        text <- readFile page
        shownJson <- case blocks "```json" (lines text) of
            first : _ -> pure (unlines first)
            [] -> fail "the page has no context.json example"
        names <- either fail pure (pinNames shownJson)
        names `shouldSatisfy` (not . null)
        withContextStage $ \stage -> do
            createDirectoryIfMissing True (stageLayer stage)
            writeFile (stageLayer stage </> "context.json") shownJson
            writeFile (stageLayer stage </> "self.ttl") ""
            status <- contextAt stage ["status"]
            (runExit status, runErr status) `shouldBe` (ExitSuccess, "")
            forM_ names $ \name ->
                runOut status `shouldSatisfy` isInfixOf name
    it "page-is-checked: the session shown is what the program prints" $ do
        text <- readFile page
        let session =
                concatMap steps (blocks "```console" (lines text))
        map (take 3 . words . fst) session
            `shouldSatisfy` \commands ->
                all
                    (\c -> ["cwt", "context", c] `elem` commands)
                    ["init", "pin", "commit"]
        withContextStage $ \stage -> do
            _ <-
                treasuryPackageCopy
                    (stageDir stage </> "rules-internal-movement")
            foldM_ (runStep stage) () session
            -- then the step after the commit, up to the line the page shows
            command <- case blocks "```sh" (lines text) of
                [[one]] -> pure one
                _ -> fail "the page has no sign command to run"
            shown <- case blocks "```text" (lines text) of
                (one : _) : _ -> pure one
                _ -> fail "the page shows no context line"
            signStep stage command shown
    it "says what does not read the layer, and what the layer supersedes" $ do
        text <- readFile page
        let said = lines text
        said
            `shouldSatisfy` any
                (\l -> all (`isInfixOf` l) ["`sign-tx`", "`send`"])
        text `shouldSatisfy` isInfixOf "supersedes"

runStep :: Stage -> () -> (String, [String]) -> IO ()
runStep stage () (command, shown) = do
    arguments <- case words command of
        "cwt" : rest -> pure (map (atHome stage) rest)
        _ -> fail ("the session runs something else than cwt: " <> command)
    result <- cwtAt stage [] arguments
    (command, runExit result, runErr result)
        `shouldBe` (command, ExitSuccess, "")
    identity <- identityOf' (stageLayer stage)
    let said = map (atPage stage identity) (outLines result)
    (command, said) `shouldBe` (command, shown)

{- | Run the page's sign command on the treasury bundle with no
passphrase to give: it writes the line the page shows after the rule set
line, and stops at the passphrase.
-}
signStep :: Stage -> String -> String -> IO ()
signStep stage command shown = do
    BS.readFile treasuryBundleFile
        >>= BS.writeFile (stageDir stage </> "bundle.json")
    writeVaultOf (stageDir stage </> "signer.age") (testKey 1)
    arguments <- case words command of
        "cwt" : "sign" : rest ->
            pure ("sign" : map (atHome stage) rest)
        _ -> fail ("the page does not run cwt sign: " <> command)
    result <- cwtAt stage [] arguments
    identity <- identityOf' (stageLayer stage)
    let said = map (atPage stage identity) (lines (runErr result))
        (earlier, from) = break (== shown) said
    runExit result `shouldBe` ExitFailure 25
    from `shouldSatisfy` (not . null)
    earlier `shouldSatisfy` any ("rule set: " `isPrefixOf`)

-- | A line the program printed, as the page writes it.
atPage :: Stage -> String -> String -> String
atPage stage identity =
    replace identity "sha256:<identity of the layer>"
        . replace (stageDir stage) "/home/me"
        . replace (stageXdg stage) "/home/me/.config"

-- | A path of the page as the stage has it.
atHome :: Stage -> String -> String
atHome stage =
    replace "/home/me" (stageDir stage)
        . replace "/home/me/.config" (stageXdg stage)

replace :: String -> String -> String -> String
replace from to = go
  where
    go [] = []
    go text@(c : rest) = case stripPrefix from text of
        Just remainder -> to <> go remainder
        Nothing -> c : go rest

-- | The commands of a console block, each with what it printed.
steps :: [String] -> [(String, [String])]
steps = \case
    [] -> []
    l : rest
        | Just command <- stripPrefix "$ " l ->
            let (printed, more) = break ("$ " `isPrefixOf`) rest
            in  (command, printed) : steps more
        | otherwise -> steps rest

-- | The lines inside each block that opens with the fence.
blocks :: String -> [String] -> [[String]]
blocks fence = go
  where
    go [] = []
    go (l : rest)
        | l == fence =
            let (block, remaining) = break (== "```") rest
            in  block : go (drop 1 remaining)
        | otherwise = go rest

pinNames :: String -> Either String [String]
pinNames shownJson =
    case eitherDecodeStrict (TE.encodeUtf8 (T.pack shownJson)) of
        Right (Object o)
            | Just (Array pins) <- KeyMap.lookup "packages" o ->
                Right
                    [ T.unpack name
                    | Object pin <- toList pins
                    , Just (String name) <- [KeyMap.lookup "name" pin]
                    ]
        other -> Left ("not a layer: " <> show (void other))
