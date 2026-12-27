{-# LANGUAGE TemplateHaskell #-}
module SpliceIO where

import Language.Haskell.TH
import System.Environment (lookupEnv)

-- A splice may run any IO. This one only reads; analysing a file runs its
-- splices, so a file is trusted as much as the code of a build.
home :: Maybe String
home = $(runIO (lookupEnv "HOME") >>= \h -> [| h |])

compileTime :: Bool
compileTime = $(runIO (pure True) >>= \b -> if b then [| True |] else [| False |])
