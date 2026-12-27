{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module SpliceZoo where

import Language.Haskell.TH

-- Every kind of splice that can be written without another module.
answer :: Int
answer = $(litE (integerL 42))

pairType :: $(appT (appT (tupleT 2) (conT ''Int)) (conT ''Bool))
pairType = (1, True)

fromPattern :: Maybe Int -> Int
fromPattern $(conP 'Just [varP (mkName "n")]) = n
fromPattern _ = 0

$(pure [])

$(do
    let names = [mkName ("generated" ++ show i) | i <- [1 .. 5 :: Int]]
    pure [ValD (VarP n) (NormalB (LitE (IntegerL (fromIntegral i)))) [] | (n, i) <- zip names [1 :: Int ..]])

nested :: Int
nested = $(let inner = [| 1 + 2 |] in [| $inner * 2 |])

typed :: Int
typed = $$([|| 7 * 6 ||])

describeReified :: String
describeReified = $(do
    info <- reify ''Maybe
    case info of
      TyConI (DataD _ n _ _ cons _) -> stringE (nameBase n ++ " has " ++ show (length cons) ++ " constructors")
      _ -> stringE "not a data type")
