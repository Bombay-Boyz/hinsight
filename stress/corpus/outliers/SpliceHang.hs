{-# LANGUAGE TemplateHaskell #-}
module SpliceHang where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Language.Haskell.TH

a :: Int
a = $(runIO (forever (threadDelay 1000000)))
