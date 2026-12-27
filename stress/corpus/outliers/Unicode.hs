module Unicode where

-- Identifiers in other scripts; the mismatch comes after them on one line.
αβγ :: Int
αβγ = 3

größe :: String
größe = "Maß"

名前 :: Int -> Int
名前 x = x + αβγ

bad :: String
bad = 名前 αβγ ++ größe
