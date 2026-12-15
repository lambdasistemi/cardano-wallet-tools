{- |
Module      : Cardano.Wallet.Tools.Wallet.ChainBackendSpec
Description : The chain backend and the provider settings of the tree
License     : Apache-2.0

The provider's URL, the file holding its token and the directory of the
network time are settings of the tree like the network magic: a flag, a
variable and a key of the wallet configuration file give the same
value, and a command that is not @submit@ never touches the backend. The
content of the token file is not printed by any run.
-}
module Cardano.Wallet.Tools.Wallet.ChainBackendSpec (spec) where

import Cardano.Wallet.Tools.Wallet (exitStatuses)
import Control.Monad (forM_)
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.List (isInfixOf)
import Support.Chain
import Support.Loopback (withLoopback)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.ChainBackend: the backend and its settings"
        $ do
            settingsRows
            offlineRows
            tokenRows
            statusRows

-- | The arguments that name every provider setting by flag.
byFlag :: [String]
byFlag =
    [ "submit"
    , "bundle.json"
    , "--witnesses"
    , "w"
    , "--network-magic"
    , "42"
    , "--koios-url"
    , "http://provider.example/api/v1"
    , "--koios-token-file"
    , "token"
    , "--network-time"
    , "time"
    ]

settingsRows :: Spec
settingsRows = describe "provider settings" $ do
    let bare =
            [ "submit"
            , "bundle.json"
            , "--witnesses"
            , "w"
            , "--network-magic"
            , "42"
            ]
        variables =
            [ ("CWT_KOIOS_URL", "http://provider.example/api/v1")
            , ("CWT_KOIOS_TOKEN_FILE", "token")
            , ("CWT_NETWORK_TIME", "time")
            ]
    it "the tree has submit, and reads the three settings from flags" $
        parseWallet byFlag
            >>= (`shouldSatisfy` either (const False) (const True))
    it "the variables give the same command as the flags" $ do
        flagged <- parseWallet byFlag
        fromVariables <- parseWalletWith variables bare
        render fromVariables `shouldBe` render flagged
    it "the keys of the wallet configuration file give the same command" $
        withTempDir "config" $ \dir -> do
            let file = dir </> "config.yaml"
            writeFile
                file
                ( unlines
                    [ "koios-url: http://provider.example/api/v1"
                    , "koios-token-file: token"
                    , "network-time: time"
                    ]
                )
            flagged <- parseWallet byFlag
            fromFile <- parseWallet (["--wallet-config", file] <> bare)
            render fromFile `shouldBe` render flagged
    it
        "the URL is required and the refusal names the flag and the variable"
        $ do
            run <- viaCwt bare ""
            runExit run `shouldBe` ExitFailure 1
            runErr run `shouldSatisfy` isInfixOf "--koios-url"
            runErr run `shouldSatisfy` isInfixOf "CWT_KOIOS_URL"
    it "the receipt file is a flag only: no variable names it" $ do
        plain <- parseWalletWith variables bare
        withVariable <-
            parseWalletWith (variables <> [("CWT_RECEIPT", "r.json")]) bare
        render withVariable `shouldBe` render plain

offlineRows :: Spec
offlineRows = describe "commands that are not submit" $
    it "never call the backend" $ do
        fake <- newFake setup
        (code, _, _) <-
            runSubmitArgs
                fake
                ["bundle", "check", "test/fixtures/bundle/unsigned-bundle.json"]
        code `shouldBe` ExitSuccess
        fakeEvents fake `shouldReturn` []
        sentIds fake `shouldReturn` []

tokenRows :: Spec
tokenRows = describe "the token file" $ do
    let canary = "CANARY-token-9f3a2c71-never-printed"
        runCwt s url token =
            viaCwt
                ( [ "submit"
                  , scBundle s
                  , "--witnesses"
                  , scWitnessDir s
                  , "--koios-url"
                  , url
                  , "--network-magic"
                  , "42"
                  ]
                    <> maybe [] (\file -> ["--koios-token-file", file]) token
                )
                ""
        bearer = "Bearer " <> canary
        -- the name of a header is not case sensitive, its value is exact
        authorizations request =
            [ dropWhile (== ' ') value
            | line <- map (filter (/= '\r')) (lines (BC.unpack request))
            , let (name, rest) = break (== ':') line
            , map toLower name == "authorization"
            , value <- [drop 1 rest]
            ]
    it
        "is read and sent as the bearer of every request, and never printed"
        $ withTempDir "token"
        $ \dir -> withScenario $ \s ->
            withLoopback $ \url requests -> do
                let token = dir </> "token"
                writeFile token (canary <> "\n")
                run <- runCwt s url (Just token)
                runExit run `shouldBe` ExitFailure 12
                seen <- requests
                seen `shouldSatisfy` (not . null)
                forM_ seen $ \request ->
                    authorizations request `shouldBe` [bearer]
                runOut run `shouldSatisfy` (not . isInfixOf canary)
                runErr run `shouldSatisfy` (not . isInfixOf canary)
                runErr run `shouldSatisfy` isInfixOf "provider"
    it
        "is not invented: without a token file no request carries an authorization"
        $ withScenario
        $ \s ->
            withLoopback $ \url requests -> do
                run <- runCwt s url Nothing
                runExit run `shouldBe` ExitFailure 12
                seen <- requests
                seen `shouldSatisfy` (not . null)
                forM_ seen $ \request ->
                    authorizations request `shouldBe` []
    it
        "a token file that cannot be read is refused by its name and no request is made"
        $ withTempDir "token"
        $ \dir -> withScenario $ \s ->
            withLoopback $ \url requests -> do
                let token = dir </> "no-such-token"
                run <- runCwt s url (Just token)
                runExit run `shouldBe` ExitFailure 12
                runErr run `shouldSatisfy` isInfixOf token
                requests `shouldReturn` []
                runOut run `shouldSatisfy` (not . isInfixOf canary)

-- | A parse result as text: what it read, or that it refused.
render :: (Show a) => Either e a -> Either String String
render = either (const (Left "refused")) (Right . show)

statusRows :: Spec
statusRows = describe "exit statuses" $
    it "the tree lists Singular's statuses where the outcome is the same" $ do
        let table = exitStatuses
        forM_ [10, 11, 12, 13, 15] $ \status ->
            lookup status table `shouldSatisfy` maybe False (not . null)
        map fst table `shouldSatisfy` all (`notElem` [14, 16, 17, 18, 19])
