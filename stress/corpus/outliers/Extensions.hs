{-# LANGUAGE Arrows, ImplicitParams, MultiWayIf, ViewPatterns, PatternSynonyms, RecordWildCards, NamedFieldPuns, OverloadedRecordDot, LambdaCase, BangPatterns, TupleSections, NumericUnderscores, BinaryLiterals, MagicHash, UnboxedTuples, TypeApplications, QuantifiedConstraints, LinearTypes #-}
module Extensions where

import Control.Arrow (Arrow, arr, (>>>))
import GHC.Exts (Int (I#), (+#))

data Config = Config {name :: String, size :: Int}

pattern Small :: Config
pattern Small <- (isSmall -> True)

isSmall :: Config -> Bool
isSmall c = c.size < 10

describe :: Config -> String
describe Config {..} = name ++ show size

pick :: Int -> String
pick n = if | n < 0 -> "neg" | n == 0 -> "zero" | otherwise -> "pos"

counter :: (?step :: Int) => Int -> Int
counter n = n + ?step

arrowy :: Arrow a => a Int Int
arrowy = proc x -> do
  y <- arr (+ 1) -< x
  returnA' -< y * 2
  where
    returnA' = arr id

linear :: a %1 -> a
linear x = x

sumHash :: Int -> Int -> Int
sumHash (I# a) (I# b) = I# (a +# b)

million :: Int
million = 1_000_000 + 0b1010

lam :: Maybe Int -> Int
lam = \case
  Just !n -> n
  Nothing -> 0
