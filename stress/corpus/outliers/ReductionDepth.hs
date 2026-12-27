{-# LANGUAGE TypeFamilies, DataKinds, UndecidableInstances #-}
module ReductionDepth where

type family Loop a where
  Loop a = Loop [a]

x :: Loop Int
x = undefined

y :: Int
y = x
