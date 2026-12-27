{-# LANGUAGE DataKinds, GADTs, KindSignatures, TypeFamilies, TypeOperators, UndecidableInstances, StandaloneKindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, TypeApplications #-}
module TypeLevel where

import Data.Kind (Type)
import GHC.TypeLits (Nat, KnownNat, natVal, type (+))
import Data.Proxy (Proxy (..))

type Vec :: Nat -> Type -> Type
newtype Vec n a = Vec [a]

mk3 :: a -> a -> a -> Vec 3 a
mk3 a b c = Vec [a, b, c]

append :: Vec n a -> Vec m a -> Vec (n + m) a
append (Vec xs) (Vec ys) = Vec (xs ++ ys)

len :: forall n a. KnownNat n => Vec n a -> Integer
len _ = natVal (Proxy @n)

type family Elem (c :: Type) :: Type where
  Elem [a] = a
  Elem (Maybe a) = a

firstOf :: [a] -> Elem [a]
firstOf = head

wrongLength :: Vec 4 Int
wrongLength = mk3 1 2 3
