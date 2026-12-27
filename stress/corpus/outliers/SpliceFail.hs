{-# LANGUAGE TemplateHaskell #-}
module SpliceFail where

import Language.Haskell.TH

ok :: Int
ok = $(litE (integerL 1))

broken :: Int
broken = $(fail "this splice stops compilation")
