module Field (Record (..), build, read1) where

data Record = Record {size :: Int}

build :: Record
build = Record {size = 1}

read1 :: Record -> Int
read1 r = size r
