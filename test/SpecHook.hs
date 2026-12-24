{- |
Module      : SpecHook
Description : The whole suite runs with a home of its own
License     : Apache-2.0

No spec may read the real @~\/.config@: the wallet configuration file and
the context layer are both found from the home directory. The suite gets
a private one, and none of the wallet's variables of the person who runs
it; a spec that needs a file or a layer names it or sets its own home.
-}
module SpecHook (hook) where

import Control.Monad (forM_, when)
import Data.List (isPrefixOf)
import Support.Vault (withTempDir)
import System.Environment (getEnvironment, setEnv, unsetEnv)
import System.FilePath ((</>))
import Test.Hspec (Spec, aroundAll_)

-- | Wrap every spec of the suite.
hook :: Spec -> Spec
hook = aroundAll_ $ \specs ->
    withTempDir "home" $ \home -> do
        inherited <- getEnvironment
        forM_ (map fst inherited) $ \name ->
            when ("CWT_" `isPrefixOf` name) $ unsetEnv name
        setEnv "HOME" home
        setEnv "XDG_CONFIG_HOME" (home </> ".config")
        specs
