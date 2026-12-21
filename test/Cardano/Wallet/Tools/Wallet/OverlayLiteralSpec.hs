{- |
Module      : Cardano.Wallet.Tools.Wallet.OverlayLiteralSpec
Description : An overlay entity's cardano:bech32 reaches the graph the rules run over
License     : Apache-2.0

A rule set package gives an entity of its overlay the whole address of the
payer as a @cardano:bech32@ literal, and a rule joins the address of an
output to that entity by the equal text. The graph the rules run over holds
the literal only when the rule library's overlay loader keeps the literal
properties of a Turtle entity. The overlay is written here, at run time,
with the address of a key the ledger builds, so the text the rule compares
is obtained from a producer and not typed into the fixture; the rule is the
fixture's, and the program under test is the one that checks a bundle.
-}
module Cardano.Wallet.Tools.Wallet.OverlayLiteralSpec (spec) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Data.Aeson (Value (String))
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.Ledger
import Support.RuleRuns
import Support.Rules
import Support.Wallet
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "the overlay literal reaches cwt: a package overlay gives the payer its cardano:bech32"
        $ do
            it
                "a transaction that pays the address of the payer entity passes the rule that joins them by the equal text"
                $ withStage [paying 1 20_000_000]
                $ \dir -> do
                    rules <- packageWithPayer dir fixedKey
                    run <- checkRules rules dir
                    packagePassOf rules run
            it
                "the same transaction is refused when the payer entity carries another address: the rule can fail"
                $ withStage [paying 1 20_000_000]
                $ \dir -> do
                    rules <- packageWithPayer dir strangerKey
                    run <- checkRules rules dir
                    refusedByCheck run
                    runErr run `shouldSatisfy` isInfixOf message
            it
                "an entity that also carries a typed and a language-tagged literal is read, and still joins by its address"
                $ withStage [paying 1 20_000_000]
                $ \dir -> do
                    rules <- packageWithPayer' typedExtras dir fixedKey
                    run <- checkRules rules dir
                    packagePassOf rules run
  where
    typedExtras =
        [ "<urn:signer:overlay#signer_payer> cardano:deposit \"2000000\"^^<http://www.w3.org/2001/XMLSchema#integer> ."
        , "<urn:signer:overlay#signer_payer> rdfs:comment \"the payer\"@en ."
        ]
    message = "an output is paid to an address that is not the payer's"

{- | A package whose one rule joins an output to the payer by the equal
@cardano:bech32@, and whose overlay gives the payer the address of the key.
-}
packageWithPayer
    :: FilePath -> SignKeyDSIGN Ed25519DSIGN -> IO FilePath
packageWithPayer = packageWithPayer' []

-- | The same, with statements added to the overlay.
packageWithPayer'
    :: [String] -> FilePath -> SignKeyDSIGN Ed25519DSIGN -> IO FilePath
packageWithPayer' extras dir key = do
    rules <-
        writeRuleSet
            (dir </> "package")
            noRules
                { specShapes =
                    ["overlay-literal/payer-by-address.shacl.ttl"]
                , specEvidence = ["overlay"]
                , specExtra = [("overlay", String "overlay/payer.ttl")]
                }
    createDirectoryIfMissing True (rules </> "overlay")
    writeFile
        (rules </> "overlay" </> "payer.ttl")
        (payerWithAddress key <> unlines extras)
    pure rules

-- | The overlay: the payer, with its address as a literal and its key hash.
payerWithAddress :: SignKeyDSIGN Ed25519DSIGN -> String
payerWithAddress key =
    unlines
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix : <urn:signer:overlay#> ."
        , ""
        , ":signer_payer a cardano:Entity ;"
        , "  rdfs:label \"signer.payer\" ;"
        , "  cardano:bech32 \""
            <> T.unpack (addressText (addressOf key))
            <> "\" ;"
        , "  cardano:hasIdentifier _:signer_payer ."
        , ""
        , "_:signer_payer a cardano:Identifier ;"
        , "  cardano:leafType \"PaymentKey\" ;"
        , "  cardano:bytesHex \""
            <> BC.unpack (B16.encode (keyHashBytes key))
            <> "\" ."
        ]
