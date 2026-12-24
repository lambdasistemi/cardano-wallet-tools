{- |
Module      : Cardano.Wallet.Tools.Wallet.SignSessionDocsSpec
Description : The session and the refusals the pages show are the program's
License     : Apache-2.0

The end of a session of @cwt sign@ and each of its refusals, as
@docs\/bundle.md@ and @docs\/context.md@ show them, are produced by
running the program and compared line for line.
-}
module Cardano.Wallet.Tools.Wallet.SignSessionDocsSpec (spec) where

import Data.Aeson (encode, object, (.=))
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Support.BeforeSigning
import Support.Context
    ( PassRun (..)
    , PinEntry (..)
    , Stage (..)
    , contextAt
    , errLines
    , namedPackage
    )
import Support.Ledger (fixedKey, strangerKey, thirdKey)
import Support.Offline
    ( otherPassphrase
    , secretText
    , skeyEnvelope
    , writeVaultFrom
    , writeVaultOf
    )
import Support.RuleRuns (allKeep)
import Support.SignViewFlow (readUtf8)
import Support.Terminal (Outcome (..))
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = describe "Cardano.Wallet.Tools.Wallet: the pages show sign" $ do
    it "bundle.md: the block, the prompt and the announcement" $
        withSignStage $ \stage -> do
            package <- namedPackage (stageDir stage) "payments"
            writeVaultOf (stageDir stage </> "payment.age") fixedKey
            recordVaults stage [["payment.age", addressOn testnet fixedKey]]
            _ <-
                contextAt
                    stage
                    [ "pin"
                    , pinDirectory package
                    , "--identity"
                    , pinIdentity package
                    ]
            _ <- contextAt stage ["commit"]
            outcome <-
                signOnTerminal
                    stage
                    "payment.age"
                    []
                    [(utf8 "refuse: ", BC.unpack secretText <> "\n")]
            signedInto "." allKeep (outcomeResult outcome)
            shown <- shownAfter "<!-- sign-session -->" "docs/bundle.md"
            dropWhile
                (/= blockHeader)
                (terminalLines (outcomeTerminal outcome))
                `shouldBe` map (utf8 . ofPackage (pinIdentity package)) shown
    it "bundle.md and context.md: each refusal" $
        withSignStage $ \stage -> do
            refusals <- refusalsOf stage
            shown <- shownAfter "<!-- sign-refusals -->" "docs/bundle.md"
            refusals `shouldBe` shown
            recorded <-
                shownAfter "<!-- record-refusals -->" "docs/context.md"
            recorded `shouldBe` filter aboutTheRecord refusals
    it "bundle.md: the warning with no package, the key with no record" $
        withSignStage $ \stage -> do
            sealed stage "payment.age"
            said <- saying stage "payment.age" []
            linesShown "<!-- sign-no-package -->" said ["  warning: "]
            linesShown "<!-- sign-no-record -->" said ["  signing key: "]
    it "bundle.md: a package whose identity is not pinned" $
        withSignStage $ \stage -> do
            package <- namedPackage (stageDir stage) "payments"
            sealed stage "payment.age"
            said <-
                saying
                    stage
                    "payment.age"
                    ["--rules", pinDirectory package]
            shown <-
                shownAfter "<!-- sign-not-pinned -->" "docs/bundle.md"
            filter
                ( \l ->
                    any
                        (`isPrefixOf` l)
                        ["  rule set: ", "  compare that "]
                )
                said
                `shouldBe` map (ofPackage (pinIdentity package)) shown
    it "bundle.md: a vault recorded under another identity only" $
        withSignStage $ \stage -> do
            writeVaultFrom
                (stageDir stage </> "payment.age")
                secretText
                (identitiesVault [("work", fixedKey)])
            recordVaults
                stage
                [
                    [ "payment.age"
                    , addressOn testnet fixedKey
                    , "--vault-identity"
                    , "work"
                    ]
                ]
            said <- saying stage "payment.age" []
            linesShown
                "<!-- sign-other-identity -->"
                said
                ["  signing key: "]
    it "bundle.md: a key file" $
        withSignStage $ \stage -> do
            BS.writeFile
                (stageDir stage </> "payment.skey")
                (skeyEnvelope fixedKey)
            run <-
                onDescriptor
                    stage
                    [ "sign"
                    , "bundle.json"
                    , "--signing-key"
                    , "payment.skey"
                    ]
            runExit (passRun run) `shouldBe` ExitSuccess
            linesShown
                "<!-- sign-key-file -->"
                (errLines (passRun run))
                ["  key file: ", "  signing key: "]
  where
    sealed stage name =
        writeVaultOf (stageDir stage </> name) fixedKey
    saying stage vault extra = do
        run <- signOnDescriptor stage vault extra
        runExit (passRun run) `shouldBe` ExitSuccess
        pure (errLines (passRun run))
    linesShown marker said kinds = do
        shown <- shownAfter marker "docs/bundle.md"
        filter (\l -> any (`isPrefixOf` l) kinds) said
            `shouldBe` shown

-- | Whether the refusal is one of the two about a recorded address.
aboutTheRecord :: String -> Bool
aboutTheRecord line' =
    any
        (`isInfixOf` line')
        ["recorded for the vault", "another key than expected"]

-- | The line of each refusal, in the order @sign@ meets them.
refusalsOf :: Stage -> IO [String]
refusalsOf stage = do
    let at name = stageDir stage </> name
        sound name = writeVaultOf (at name) fixedKey
    sound "replaced.age"
    writeVaultOf (at "unlisted.age") strangerKey
    recordVaults
        stage
        [ ["unlisted.age", addressOn testnet strangerKey]
        , ["replaced.age", addressOn testnet fixedKey]
        ]
    writeVaultOf (at "replaced.age") thirdKey
    BS.writeFile (at "notes.age") "not a vault\n"
    sound "heavy.age"
    BS.readFile (at "heavy.age")
        >>= BS.writeFile (at "heavy.age") . atFactorNineteen
    writeVaultFrom
        (at "other.age")
        otherPassphrase
        (skeyEnvelope fixedKey)
    sound "damaged.age"
    BS.readFile (at "damaged.age")
        >>= BS.writeFile (at "damaged.age") . lastByteFlipped
    writeVaultFrom (at "empty.age") secretText "[]"
    writeVaultFrom (at "two.age") secretText keylessIdentity
    mapM
        refusalOf
        [ ("notes.age", [])
        , ("heavy.age", [])
        , ("unlisted.age", [])
        , ("other.age", [])
        , ("damaged.age", [])
        , ("empty.age", [])
        , ("two.age", ["--vault-identity", "cold"])
        , ("replaced.age", [])
        ]
  where
    refusalOf (vault, extra) = do
        run <- signOnDescriptor stage vault extra
        runExit (passRun run) `shouldBe` ExitFailure 25
        pure (last (errLines (passRun run)))
    atFactorNineteen bytes =
        let (whole, from) = BS.breakSubstring " 10\n" bytes
        in  whole <> " 19\n" <> BS.drop 4 from
    lastByteFlipped bytes =
        BS.init bytes <> BS.singleton (BS.last bytes `xor` 1)
    keylessIdentity =
        BSL.toStrict . encode $
            object
                [ "cardanoTxSignVault"
                    .= object
                        [ "version" .= (1 :: Int)
                        , "identities"
                            .= object
                                [ "cold"
                                    .= object
                                        [ "label" .= ("cold" :: String)
                                        , "keyHash" .= ("" :: String)
                                        , "source"
                                            .= object
                                                [ "kind"
                                                    .= ( "cardano-cli-skey"
                                                            :: String
                                                       )
                                                ]
                                        ]
                                ]
                        ]
                ]

-- | The lines of the first block of a page after the marker.
shownAfter :: String -> FilePath -> IO [String]
shownAfter marker page = do
    text <- readUtf8 page
    let below = drop 1 (dropWhile (/= marker) (lines text))
        block =
            takeWhile (/= "```")
                . drop 1
                . dropWhile (not . ("```" `isPrefixOf`))
                $ below
    block `shouldSatisfy` (not . null)
    pure block

{- | A line of the page with the placeholders it writes for a rule set
package, as the other sections of the page do, filled with the package of
the stage.
-}
ofPackage :: String -> String -> String
ofPackage identity line' =
    case stripPrefix "  rule set: <name> <version> <identity>" line' of
        Just pinned ->
            "  rule set: payments 1.0.0 " <> identity <> pinned
        Nothing -> line'
