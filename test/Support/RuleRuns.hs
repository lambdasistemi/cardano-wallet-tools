{- |
Module      : Support.RuleRuns
Description : Staging a bundle and running cwt on it under a rule set
License     : Apache-2.0

A directory with a bundle, a vault and a plaintext key, and the two
commands run on it: what the rule specs share.
-}
module Support.RuleRuns
    ( withStage
    , writeBundle
    , lastBreaks
    , allKeep
    , vaultArgs
    , keyFileArgs
    , signWith
    , signRules
    , checkRules
    , viaCwtEnv
    , witnesses
    , refusedToSign
    , refusedByCheck
    , signed
    , linesWith
    , viewOf
    ) where

import Cardano.Wallet.Tools.Ledger.Bundle (encodeBundle)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Support.Ledger
import Support.Offline
import Support.Rules (paying)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

-- | A directory with a bundle of the transactions and a vault of its key.
withStage :: [ConwayTx] -> (FilePath -> IO a) -> IO a
withStage txs action = withTempDir "rules" $ \dir -> do
    writeBundle dir txs
    writeVaultOf (dir </> "fixed.age") fixedKey
    BS.writeFile (dir </> "fixed.skey") (skeyEnvelope fixedKey)
    action dir

writeBundle :: FilePath -> [ConwayTx] -> IO ()
writeBundle dir =
    BS.writeFile (dir </> "bundle.json") . encodeBundle . bundleOf

-- | Three transactions, the last one breaking the payment rule.
lastBreaks :: [ConwayTx]
lastBreaks = [paying 1 20_000_000, paying 2 30_000_000, paying 3 5_000_000]

-- | Three transactions that keep the payment rule.
allKeep :: [ConwayTx]
allKeep = [paying 1 20_000_000, paying 2 30_000_000, paying 3 40_000_000]

vaultArgs :: FilePath -> [String]
vaultArgs dir =
    ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "3"]

keyFileArgs :: FilePath -> [String]
keyFileArgs dir = ["--signing-key", dir </> "fixed.skey"]

-- | @cwt sign@ on the stage, with a passphrase on descriptor 3.
signWith
    :: [(String, String)] -> FilePath -> [String] -> [String] -> IO Run
signWith environment dir signer extra = do
    secret <- passphraseFile dir secretText
    cwtWith
        environment
        secret
        (["sign", dir </> "bundle.json"] <> signer <> extra)

-- | @cwt sign@ with the vault, the rule set in the environment.
signRules :: FilePath -> FilePath -> IO Run
signRules rules dir = signWith [("CWT_RULES", rules)] dir (vaultArgs dir) []

checkRules :: FilePath -> FilePath -> IO Run
checkRules rules dir =
    viaCwtEnv
        [("CWT_RULES", rules)]
        ["bundle", "check", dir </> "bundle.json"]

viaCwtEnv :: [(String, String)] -> [String] -> IO Run
viaCwtEnv environment args = invokeEnv Cwt environment args ""

witnesses :: FilePath -> IO [FilePath]
witnesses dir = filter (".witness" `isSuffixOf`) <$> listDirectory dir

-- | A refusal of @sign@: status 25, nothing printed, no witness.
refusedToSign :: FilePath -> Run -> Expectation
refusedToSign dir run = do
    runExit run `shouldBe` ExitFailure 25
    runOut run `shouldBe` ""
    witnesses dir `shouldReturn` []

refusedByCheck :: Run -> Expectation
refusedByCheck run = do
    runExit run `shouldBe` ExitFailure 22
    runOut run `shouldBe` ""

signed :: FilePath -> Int -> Run -> Expectation
signed dir count run = do
    (runExit run, runErr run)
        `shouldSatisfy` (\(e, _) -> e == ExitSuccess)
    length (lines (runOut run)) `shouldBe` count
    length <$> witnesses dir `shouldReturn` count

-- | The lines of a run's standard error that carry every piece.
linesWith :: [String] -> Run -> [String]
linesWith pieces run =
    filter
        (\line -> all (`isInfixOf` line) pieces)
        (lines (runErr run))

-- | The lines of a signer's view of the transaction with that identity.
viewOf :: ConwayTx -> Run -> [String]
viewOf tx run =
    case dropWhile (not . isHeader) (lines (runErr run)) of
        header : rest -> header : takeWhile ("  " `isPrefixOf`) rest
        [] -> []
  where
    isHeader line =
        "transaction " `isPrefixOf` line
            && hexOf (identityOf tx) `isInfixOf` line
