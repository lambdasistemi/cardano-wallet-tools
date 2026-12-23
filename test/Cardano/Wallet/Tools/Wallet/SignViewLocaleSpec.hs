{- |
Module      : Cardano.Wallet.Tools.Wallet.SignViewLocaleSpec
Description : The view is printed whole under any locale
License     : Apache-2.0

@cwt sign@ run as a process under the C locale, which cannot write a
character outside ASCII, and under a UTF-8 one: the view and the exit are
the same, up to the refusal on a passphrase descriptor that is not open.
-}
module Cardano.Wallet.Tools.Wallet.SignViewLocaleSpec (spec) where

import Cardano.Ledger.Api.Tx.AuxData (Metadatum (..))
import Cardano.Wallet.Tools.Ledger.Bundle (encodeBundle)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, stripPrefix)
import Data.Text qualified as T
import Support.Ledger (bundleOf)
import Support.SignView
import Support.Vault (withTempDir)
import Support.Wallet (Run (..), childEnvironment)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.Process
    ( CreateProcess (..)
    , proc
    , readCreateProcessWithExitCode
    )
import Test.Hspec

cLocale, utf8Locale :: [(String, String)]
cLocale = [("LC_ALL", "C")]
utf8Locale = [("LC_ALL", "C.UTF-8")]

spec :: Spec
spec = describe "cwt sign under a locale that writes ASCII only" $ do
    it "is given the locale the test names, whatever the parent's is" $ do
        inherited <- getEnvironment
        let child =
                childEnvironment
                    cLocale
                    (utf8Locale <> [("LC_ALL", "en_US.UTF-8")] <> inherited)
        filter ((== "LC_ALL") . fst) child `shouldBe` cLocale
        (code, out, _) <-
            readCreateProcessWithExitCode
                (proc "sh" ["-c", "printf %s \"$LC_ALL\""]){env = Just child}
                ""
        (code, out) `shouldBe` (ExitSuccess, "C")
    it
        "prints the whole view of the treasury bundle, network line included"
        $ do
            let run locale =
                    signViewRunWith
                        locale
                        (Just treasuryRulesDirectory)
                        treasuryMagic
                        treasuryBundleFile
            narrow <- run cLocale
            wide <- run utf8Locale
            lines (runErr narrow) `shouldContain` ["before you sign:"]
            take 1 (lines (runErr narrow))
                `shouldBe` ["network: Mainnet · real ADA"]
            runExit narrow `shouldBe` ExitFailure 25
            runExit narrow `shouldBe` runExit wide
            wherever (runErr narrow) `shouldBe` wherever (runErr wide)
            runOut narrow `shouldBe` ""
    it
        "prints text outside ASCII that the transaction carries, and ends as under UTF-8"
        $ withTempDir "locale"
        $ \dir -> do
            let note' = "café ✓ 漢字"
                tx = withMetadata [(674, S (T.pack note'))] plainTx
                bundle = dir </> "accented.json"
                run locale = signViewRunWith locale Nothing "42" bundle
            BS.writeFile bundle (encodeBundle (bundleOf [tx]))
            narrow <- run cLocale
            wide <- run utf8Locale
            runExit wide `shouldBe` ExitFailure 25
            runErr wide `shouldSatisfy` isInfixOf note'
            wherever (runErr narrow) `shouldBe` wherever (runErr wide)
            runExit narrow `shouldBe` runExit wide

{- | What was written, the vault named without its directory, every
newline where it was: each run stages the vault in a directory of its
own, which the block names.
-}
wherever :: String -> String
wherever text = case break (== '\n') text of
    (first', newline : rest) -> nameOnly first' <> (newline : wherever rest)
    (final, []) -> nameOnly final
  where
    nameOnly line' = case stripPrefix "  vault: " line' of
        Just path -> "  vault: " <> takeFileName path
        Nothing -> line'
