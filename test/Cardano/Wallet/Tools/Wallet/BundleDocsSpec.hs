{- |
Module      : Cardano.Wallet.Tools.Wallet.BundleDocsSpec
Description : docs/bundle.md specifies bundle version 2
License     : Apache-2.0

The page states the key a version 2 bundle adds, the way a reference
resolves, every check name of the specification (listed once, in
"Support.Resolution"), the one supported era of a producer, how the
collateral-return position is handled, and what resolving offline does
not prove.
-}
module Cardano.Wallet.Tools.Wallet.BundleDocsSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Support.Resolution (checkName, producerChecks)
import Test.Hspec

spec :: Spec
spec = do
    describe "docs/bundle.md specifies bundle version 2" $ do
        page <- runIO (readFile "docs/bundle.md")
        let says needle =
                it ("says " <> show needle) $
                    page `shouldSatisfy` isInfixOf needle
        forM_ producerChecks $ \name ->
            says ("`" <> checkName name <> "`")
        mapM_
            says
            [ "`producers`"
            , "version 2"
            , "Conway transactions only"
            , "chain inclusion"
            , "successful execution"
            , "current unspent status"
            , "network membership"
            , "stops the reading before these checks run"
            , "focus is producer evidence, not a signing target"
            , "Byron address: cannot enter the rule graph"
            , "`$this a cardano:Transaction`"
            ]

    describe "docs/bundle.md names the constructs a rule may use" $ do
        page <- runIO (readFile "docs/bundle.md")
        forM_
            [ "`SELECT DISTINCT`"
            , "`SUM`"
            , "`GROUP BY`"
            , "subqueries"
            , "integer expressions"
            , "value conservation"
            , "value-conservation.shacl.ttl"
            ]
            $ \needle ->
                it ("says " <> show needle) $
                    page `shouldSatisfy` isInfixOf needle

    describe
        "docs/bundle.md describes the scripts, certificates and withdrawals of the view"
        $ do
            page <- runIO (readFile "docs/bundle.md")
            forM_
                [ "`reference script`"
                , "`witness scripts`"
                , "`certificates`"
                , "`withdrawals`"
                , "native, Plutus V1, V2 or V3"
                , "in the order of the body"
                , "the deposit or refund"
                , "stated as `none`"
                ]
                $ \needle ->
                    it ("says " <> show needle) $
                        page `shouldSatisfy` isInfixOf needle
