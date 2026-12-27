module ScopeErrors where

import Data.Maybe (fromMaybe)

x :: Int
x = fromMaybee 0 Nothing

y :: Int
y = undefinedName + 1

z :: Strng
z = "typo in a type"
