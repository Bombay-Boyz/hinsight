module Tabs where

f :: Int -> Int
f x = case x of
	0 -> 1
	n -> n * g n
	where
		g :: Int -> Int
		g m = m + "tab"
