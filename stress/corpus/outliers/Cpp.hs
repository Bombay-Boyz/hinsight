{-# LANGUAGE CPP #-}
module Cpp where

#if __GLASGOW_HASKELL__ >= 910
version :: String
version = "ghc-9.10 or later"
#else
version :: Int
version = 0
#endif

#define TWICE(x) ((x) + (x))

twice :: Int
twice = TWICE(21)

broken :: String
broken = TWICE(1)
