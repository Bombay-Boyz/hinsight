module RigidMismatch where

pairUp :: a -> b -> (a, a)
pairUp x y = (x, y)

swap' :: (a, b) -> (b, a)
swap' (x, y) = (x, y)
