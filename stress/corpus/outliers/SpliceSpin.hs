{-# LANGUAGE TemplateHaskell #-}
module SpliceSpin where

import Language.Haskell.TH

a :: Int
a = $(runIO (let loop :: Int -> Int
                 loop n = if n < 0 then n else loop (n + 1)
             in pure $! loop 0) >>= litE . integerL . fromIntegral)
