{-# LANGUAGE TemplateHaskell #-}
module SpliceMismatch where

import Language.Haskell.TH

good :: Int
good = $(litE (integerL 5))

wrong :: String
wrong = $(litE (integerL 5))
