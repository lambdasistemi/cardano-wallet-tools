{- |
Module      : Cardano.Wallet.Tools.Wallet.SettingsSpec
Description : A value is read the same from a flag, a variable and the configuration
License     : Apache-2.0

Every setting that can come from a flag, a variable and the wallet
configuration file is accepted or refused the same way from each, with
the same value when accepted. @opt-env-conf@ reads a flag and a variable
with the reader of the setting and the file with its codec, so a value
that is checked only in the reader would pass from the file: the check is
in the type of the value, and this property holds the settings to it.
The table of settings is checked against the tree, so a setting that
gains its third source without a line here fails.
-}
module Cardano.Wallet.Tools.Wallet.SettingsSpec (spec) where

import Cardano.Wallet.Tools.Wallet
    ( WalletCommand
    , defaultWalletMount
    , walletParser
    )
import Control.Monad (forM_)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.List (intercalate, isInfixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (isJust)
import Data.Scientific (Scientific)
import Data.Text qualified as T
import OptEnvConf (Parser)
import OptEnvConf.Doc (SetDoc (..))
import Support.Offline (headOf)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , forAll
    , frequency
    , ioProperty
    , listOf1
    , withMaxSuccess
    , (===)
    )
import Test.QuickCheck qualified as QC

-- | A setting with the three sources: where it is, and what it is called.
data Case = Case
    { caseKey :: String
    -- ^ the key of the configuration file, which names the setting
    , caseCommand :: [String]
    -- ^ the command that reads it
    , caseBase :: [String]
    -- ^ what that command needs besides, given as flags
    , caseFlag :: Maybe String
    -- ^ its flag; a positional setting has none
    , caseVariable :: String
    , caseValue :: Gen (Value, String)
    -- ^ a value as the file has it and as a flag or variable spells it
    }

cases :: [Case]
cases =
    [ Case
        "signing-key"
        ["sign-tx"]
        []
        (Just "--signing-key")
        "CWT_SIGNING_KEY"
        anyText
    , Case
        "signing-key-vault"
        ["sign-tx"]
        []
        (Just "--signing-key-vault")
        "CWT_SIGNING_KEY_VAULT"
        anyText
    , Case
        "vault-identity"
        ["sign-tx"]
        ["--signing-key-vault", "v.age"]
        (Just "--vault-identity")
        "CWT_VAULT_IDENTITY"
        anyText
    , Case
        "work-factor"
        ["seal"]
        ["--signing-key", "k", "--out", "v"]
        (Just "--work-factor")
        "CWT_WORK_FACTOR"
        workFactors
    , Case "bundle" ["bundle", "check"] [] Nothing "CWT_BUNDLE" anyText
    , Case
        "rules"
        ["bundle", "check"]
        ["bundle.json"]
        (Just "--rules")
        "CWT_RULES"
        anyText
    , Case
        "rules-identity"
        ["bundle", "check"]
        ["bundle.json", "--rules", "d"]
        (Just "--rules-identity")
        "CWT_RULES_IDENTITY"
        identities
    , Case
        "local-overlay"
        ["sign"]
        ["bundle.json", "--signing-key", "k", "--rules", "d"]
        (Just "--local-overlay")
        "CWT_LOCAL_OVERLAY"
        anyText
    , Case
        "network-magic"
        ["create"]
        ["--out", "v"]
        (Just "--network-magic")
        "CWT_NETWORK_MAGIC"
        magics
    , Case
        "koios-url"
        ["submit"]
        submitBase
        (Just "--koios-url")
        "CWT_KOIOS_URL"
        anyText
    , Case
        "koios-token-file"
        ["submit"]
        (submitBase <> ["--koios-url", "u"])
        (Just "--koios-token-file")
        "CWT_KOIOS_TOKEN_FILE"
        anyText
    , Case
        "network-time"
        ["submit"]
        (submitBase <> ["--koios-url", "u"])
        (Just "--network-time")
        "CWT_NETWORK_TIME"
        anyText
    , Case
        "confirm-timeout"
        ["submit"]
        (submitBase <> ["--koios-url", "u"])
        (Just "--confirm-timeout")
        "CWT_CONFIRM_TIMEOUT"
        seconds
    , Case
        "context"
        ["context", "status"]
        []
        (Just "--context")
        "CWT_CONTEXT"
        anyText
    ]

-- | What `submit` needs besides the setting a case reads.
submitBase :: [String]
submitBase = ["b.json", "--witnesses", "w", "--network-magic", "42"]

-- | Seconds on both sides of the range a wait may take.
seconds :: Gen (Value, String)
seconds =
    frequency
        [ (6, whole <$> QC.choose (-3, 90000))
        , (1, pure (Number 1.5, "1.5"))
        , (2, whole <$> QC.elements [0, 1, 600, 86400, 86401, 2 ^ (40 :: Int)])
        ]
  where
    whole :: Integer -> (Value, String)
    whole n = (Number (fromInteger n :: Scientific), show n)

-- | Text a path or a label can be: not empty, nothing a process refuses.
anyText :: Gen (Value, String)
anyText = do
    text <-
        listOf1
            (QC.elements (['a' .. 'z'] <> ['0' .. '9'] <> "._/- :#'\"\\é"))
    pure (String (T.pack text), text)

-- | A package identity: the digest of a listing, as text.
identities :: Gen (Value, String)
identities = do
    digits <- QC.vectorOf 64 (QC.elements "0123456789abcdef")
    let text = "sha256:" <> digits
    pure (String (T.pack text), text)

-- | Network magics on both sides of the 32-bit range.
magics :: Gen (Value, String)
magics =
    frequency
        [ (4, whole <$> QC.choose (0, 3_000_000_000))
        , (2, whole <$> QC.elements [0, 1, 2, 42, 764824073, 4294967295])
        , (1, pure (Number 1.5, "1.5"))
        ,
            ( 4
            , whole
                <$> QC.elements [-1, 4294967296, 2 ^ (64 :: Int) + 42, 10 ^ (30 :: Int)]
            )
        ]
  where
    whole :: Integer -> (Value, String)
    whole n = (Number (fromInteger n :: Scientific), show n)

-- | Numbers on both sides of the range, and what is not a whole number.
workFactors :: Gen (Value, String)
workFactors =
    frequency
        [ (6, whole <$> QC.choose (-3, 25))
        , (1, pure (Number 1.5, "1.5"))
        , (1, pure (Number 1e3, "1000"))
        , -- beyond every bound: below, above a machine word, above two of them,
          -- and the numbers that wrap back into the range when narrowed
          (4, whole <$> QC.elements beyond)
        , (2, whole <$> ((+) <$> QC.elements wrapping <*> QC.choose (-3, 25)))
        ]
  where
    whole :: Integer -> (Value, String)
    whole n = (Number (fromInteger n :: Scientific), show n)
    beyond =
        [ -(2 ^ (63 :: Int)) - 1
        , -(2 ^ (64 :: Int))
        , 2 ^ (31 :: Int)
        , 2 ^ (32 :: Int) + 18
        , 2 ^ (63 :: Int)
        , 2 ^ (64 :: Int)
        , 2 ^ (64 :: Int) + 18
        , 10 ^ (30 :: Int)
        ]
    wrapping =
        [0, 2 ^ (8 :: Int), 2 ^ (32 :: Int), 2 ^ (64 :: Int), 2 ^ (65 :: Int)]

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.Settings: a value is read the same from every source"
        $ do
            it
                "reads a network magic of 42 from each source, so the case above is not vacuous"
                $ do
                    let c = headOf [k | k <- cases, caseKey k == "network-magic"]
                    (viaFlag, viaVariable, viaFile) <-
                        readThrice c ("42", Number 42)
                    forM_ [viaFlag, viaVariable, viaFile] $ \parsed ->
                        parsed `shouldSatisfy` isJust
            it "has a case for every setting that has three sources, and no other" $
                sort (threeSources (walletParser defaultWalletMount))
                    `shouldBe` sort (map caseKey cases)
            forM_ cases $ \c ->
                it
                    ( "reads "
                        <> caseKey c
                        <> " alike from the flag, the variable and the file"
                    )
                    $ withMaxSuccess 60
                    $ forAll (caseValue c)
                    $ \(json, spelled) ->
                        ioProperty $ do
                            (viaFlag, viaVariable, viaFile) <-
                                readThrice c (spelled, json)
                            pure $
                                viaFlag === viaVariable
                                    QC..&&. viaVariable === viaFile
            it
                "refuses a descriptor that is not one, however large, and does not wrap it"
                $ forM_
                    [ "-1"
                    , "2147483648"
                    , "4294967299"
                    , "18446744073709551619"
                    , "18446744073709551616"
                    ]
                $ \raw -> do
                    run <-
                        viaCwt
                            [ "seal"
                            , "--signing-key"
                            , "k"
                            , "--out"
                            , "v"
                            , "--passphrase-fd"
                            , raw
                            ]
                            ""
                    runExit run `shouldBe` ExitFailure 1
                    runErr run `shouldSatisfy` isInfixOf "a descriptor number"
                    runErr run `shouldSatisfy` isInfixOf "a descriptor number"
            it
                "ends an invalid work factor as a refused command line from each source"
                $ withTempDir "settings"
                $ \dir -> do
                    let file = dir </> "config.yaml"
                        base = ["seal", "--signing-key", "k", "--out", dir </> "v.age"]
                    BSL.writeFile
                        file
                        (encode (object [Key.fromString "work-factor" .= Number 19]))
                    viaFlag <- viaCwt (base <> ["--work-factor", "19"]) ""
                    viaVariable <- invokeEnv Cwt [("CWT_WORK_FACTOR", "19")] base ""
                    viaFile <- viaCwt (["--wallet-config", file] <> base) ""
                    map runExit [viaFlag, viaVariable, viaFile]
                        `shouldBe` replicate 3 (ExitFailure 1)
                    map runErr [viaFlag, viaVariable, viaFile]
                        `shouldSatisfy` all (isInfixOf "1 to 18")

{- | The key of each setting of the tree that has a flag or an argument, a
variable and a key of the file.
-}
threeSources :: Parser a -> [String]
threeSources tree =
    nub
        [ intercalate "." (toList path)
        | leaf <- commandPaths tree
        , s <- settingsOfPath leaf tree
        , setDocTryOption s || setDocTryArgument s
        , Just _ <- [setDocEnvVars s]
        , Just ((path, _) :| _) <- [setDocConfKeys s]
        ]

{- | The command read from the flag, from the variable and from the key of
the file. All three name the same configuration file, which a command
that reads the context layer carries: it is empty for the flag and the
variable, and then holds the key.
-}
readThrice
    :: Case
    -> (String, Value)
    -> IO
        ( Maybe WalletCommand
        , Maybe WalletCommand
        , Maybe WalletCommand
        )
readThrice c (spelled, json) = withTempDir "settings" $ \dir -> do
    let file = dir </> "config.yaml"
        parsed variables arguments =
            either (const Nothing) Just
                <$> parseWalletWith
                    variables
                    ( ["--wallet-config", file]
                        <> caseCommand c
                        <> caseBase c
                        <> arguments
                    )
    BSL.writeFile file (encode (object []))
    viaFlag <-
        parsed [] $
            maybe [spelled] (\flag -> [flag, spelled]) (caseFlag c)
    viaVariable <- parsed [(caseVariable c, spelled)] []
    BSL.writeFile
        file
        (encode (object [Key.fromString (caseKey c) .= json]))
    viaFile <- parsed [] []
    pure (viaFlag, viaVariable, viaFile)
