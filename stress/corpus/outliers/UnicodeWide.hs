module UnicodeWide where

-- Wide characters in a string and a comment (日本語 🎉) before the error on the same line.
greet :: Int
greet = length "日本語🎉 text" + "x"
