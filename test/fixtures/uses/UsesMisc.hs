module UsesMisc where

newtype P = P {px :: Int}

make :: P
make = P 1

build :: P
build = P {px = 1 + 2}

get :: P -> Int
get p = px p + 3

plus :: Int -> Int -> Int
plus = _

selector :: P -> Int
selector = _

constructor :: Int -> P
constructor = _
