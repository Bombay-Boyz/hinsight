module MissingInstance where

data Box = Box Int

main' :: IO ()
main' = do
  print (Box 1)
  print id
  print (Box 1 == Box 2)
