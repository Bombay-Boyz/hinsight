module OverlapError where

class Describe a where
  describe :: a -> String

instance Describe [a] where
  describe _ = "list"

instance Describe [Char] where
  describe _ = "string"

useIt :: String
useIt = describe ("x" :: String)
