module UsesDo where

helper :: Int
helper = 1

action :: IO Int
action = do
  x <- readLn
  y <- readLn
  return (x + y + helper)

hole :: IO Int -> (Int -> IO Int) -> IO Int
hole = _
