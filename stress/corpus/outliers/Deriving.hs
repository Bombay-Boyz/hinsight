{-# LANGUAGE DerivingVia, DeriveAnyClass, DeriveGeneric, DeriveTraversable, StandaloneDeriving, GeneralizedNewtypeDeriving, DefaultSignatures #-}
module Deriving where

import Data.Monoid (Sum (..))
import GHC.Generics (Generic)

newtype Score = Score Int
  deriving (Semigroup, Monoid) via (Sum Int)
  deriving newtype (Show, Eq, Ord, Num)

data Tree a = Leaf | Node (Tree a) a (Tree a)
  deriving stock (Show, Eq, Functor, Foldable, Traversable, Generic)

class Pretty a where
  pretty :: a -> String
  default pretty :: Show a => a -> String
  pretty = show

data Colour = Red | Green | Blue
  deriving stock (Show, Eq, Ord, Enum, Bounded)
  deriving anyclass Pretty

deriving instance Eq a => Eq (Pair a)
data Pair a = Pair a a

total :: Tree Int -> Score
total = foldMap Score

wrong :: Score
wrong = total (Node Leaf "x" Leaf)
