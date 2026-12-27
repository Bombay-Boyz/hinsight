-- |
-- Module      : Stress.Generate
-- Description : Generate large projects and extreme single files, with known outcomes.
module Stress.Generate
  ( fleetFiles,
    outlierFiles,
    writeFiles,
  )
where

import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

-- | Write each file under the folder, creating folders as needed. Text is
-- written as UTF-8 with no newline translation, so a file is byte-for-byte
-- what was generated.
writeFiles :: FilePath -> Map FilePath Text -> IO ()
writeFiles out files = mapM_ one (M.toList files)
  where
    one (rel, body) = do
      createDirectoryIfMissing True (takeDirectory (out </> rel))
      BS.writeFile (out </> rel) (encodeUtf8 body)

num :: Int -> Text
num = T.pack . show

-- | What a generated module does.
data Kind = Clean | Concurrent | Hole | Mismatch
  deriving stock (Eq)

kindOf :: Int -> Kind
kindOf i = case i `mod` 5 of
  1 -> Concurrent
  2 -> Hole
  3 -> Mismatch
  _ -> Clean

-- | The files of a fleet of packages: @packages@ cabal packages of @layers@
-- layers of @width@ modules each. Layer 0 imports nothing; a module of layer
-- n imports two of layer n-1. Only modules of the top layer, which nothing
-- imports, have faults, so every other module compiles and every fault is
-- exactly what its manifest line says. Package k>0 also has a module that
-- imports package k-1, which only a cabal environment can resolve. With one
-- package the project is a single project; the manifest lines for each
-- package are also written in the package's own folder.
fleetFiles :: Int -> Int -> Int -> Map FilePath Text
fleetFiles packages0 layers0 width0 =
  M.fromList $
    [ ("cabal.project", projectFile packages),
      (manifestName, rootManifest)
    ]
      <> concat [packageFiles p | p <- [0 .. packages - 1]]
      <> [(pkgDir p </> manifestName, packageManifest p) | p <- [0 .. packages - 1]]
  where
    packages = max 1 packages0
    layers = max 1 layers0
    width = max 2 width0
    manifestName = "expectations.txt"
    pkgDir p = "pkg" <> show p
    modName p l i = "Gen.P" <> num p <> ".L" <> num l <> ".M" <> num i
    modPath p l i = pkgDir p </> "src" </> "Gen" </> ("P" <> show p) </> ("L" <> show l) </> ("M" <> show i <> ".hs")
    fnName p l i = "v_" <> num p <> "_" <> num l <> "_" <> num i
    bridgeName p = "Gen.P" <> num p <> ".Bridge"
    bridgePath p = pkgDir p </> "src" </> "Gen" </> ("P" <> show p) </> "Bridge.hs"
    coords = [(l, i) | l <- [0 .. layers - 1], i <- [0 .. width - 1]]
    bridged p = p > 0

    projectFile n =
      T.unlines $
        ["packages:"] <> ["  " <> T.pack (pkgDir p) | p <- [0 .. n - 1]] <> ["with-compiler: ghc-9.10.3"]

    packageFiles p =
      [(pkgDir p </> ("pkg" <> show p <> ".cabal"), cabalFile p)]
        <> [(modPath p l i, moduleText p l i) | (l, i) <- coords]
        <> [(bridgePath p, bridgeText p) | bridged p]

    cabalFile p =
      T.unlines $
        [ "cabal-version: 3.0",
          "name: pkg" <> num p,
          "version: 0.1.0.0",
          "build-type: Simple",
          "",
          "library",
          "  hs-source-dirs: src",
          "  default-language: GHC2021",
          "  build-depends:",
          "    , base"
        ]
          <> ["    , pkg" <> num (p - 1) | bridged p]
          <> ["  exposed-modules:"]
          <> ["    " <> modName p l i | (l, i) <- coords]
          <> ["    " <> bridgeName p | bridged p]

    isTop l = l == layers - 1
    kindAt l i = if isTop l then kindOf i else Clean

    moduleText p l i =
      T.unlines $
        ["module " <> modName p l i <> " where", ""]
          <> ["import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)" | kindAt l i == Concurrent]
          <> [ "import " <> modName p (l - 1) j <> " (" <> fnName p (l - 1) j <> ")"
             | l > 0,
               j <- uniq [i `mod` width, (i + 1) `mod` width]
             ]
          <> ["", fnName p l i <> " :: Int -> Int", fnName p l i <> " x = " <> body p l i]
          <> extra p l i

    uniq (a : b : _) | a == b = [a]
    uniq xs = xs

    body p l i = T.intercalate " + " (terms <> [hole | kindAt l i == Hole])
      where
        terms
          | l == 0 = ["x", num i]
          | otherwise = [fnName p (l - 1) j <> " x" | j <- uniq [i `mod` width, (i + 1) `mod` width]]
        hole = "_"

    extra p l i = case kindAt l i of
      Clean -> []
      Hole -> []
      Mismatch -> ["", "bad_" <> num p <> "_" <> num l <> "_" <> num i <> " :: Int", "bad_" <> num p <> "_" <> num l <> "_" <> num i <> " = \"text\""]
      Concurrent ->
        [ "",
          "race_" <> num p <> "_" <> num l <> "_" <> num i <> " :: Int -> IO Int",
          "race_" <> num p <> "_" <> num l <> "_" <> num i <> " n = do",
          "  box <- newEmptyMVar",
          "  _ <- forkIO (putMVar box (" <> fnName p l i <> " n))",
          "  takeMVar box"
        ]

    bridgeText p =
      T.unlines
        [ "module " <> bridgeName p <> " (bridge) where",
          "",
          "import " <> modName (p - 1) 0 0 <> " (" <> fnName (p - 1) 0 0 <> ")",
          "",
          "bridge :: Int -> Int",
          "bridge = " <> fnName (p - 1) 0 0
        ]

    expectation :: FilePath -> (Int, Int, Int) -> Text
    expectation path l = T.pack path <> " | analyse | " <> expected l
    expected (l, i, _) = case kindAt l i of
      Mismatch -> "status=ok mismatches=1 holes=0 instances=0 unexplained=0"
      Hole -> "status=ok mismatches=0 holes=1 instances=0 unexplained=0"
      _ -> "status=ok mismatches=0 holes=0 instances=0 unexplained=0"

    packageManifest p =
      T.unlines $
        [ "# generated: " <> num layers <> " layers of " <> num width <> " modules",
          "# The top layer has the faults; nothing imports it."
        ]
          <> [expectation (drop (length (pkgDir p) + 1) (modPath p l i)) (l, i, p) | (l, i) <- coords]
          <> [T.pack (drop (length (pkgDir p) + 1) (bridgePath p)) <> " | analyse | env=cabal status=ok mismatches=0 holes=0 instances=0 unexplained=0" | bridged p]

    rootManifest =
      T.unlines $
        ["# generated: " <> num packages <> " packages"]
          <> [expectation (modPath p l i) (l, i, p) | p <- [0 .. packages - 1], (l, i) <- coords]
          <> [T.pack (bridgePath p) <> " | analyse | env=cabal status=ok mismatches=0 holes=0 instances=0 unexplained=0" | p <- [0 .. packages - 1], bridged p]

-- | Extreme single files, each with a line of expectations. Every file is
-- one module of its own name, placed at the folder's top.
outlierFiles :: Map FilePath Text
outlierFiles = M.fromList (manifest : [(name <> ".hs", body) | (name, body, _) <- cases])
  where
    manifest = ("expectations.txt", T.unlines ("# generated: extreme single files" : [T.pack name <> ".hs | analyse | " <> want | (name, _, want) <- cases]))
    cases =
      [ ("CrLf", T.replace "\n" "\r\n" "module CrLf where\n\nx :: Int\nx = \"a\"\n", "status=ok mismatches=1"),
        ("Bom", "\xFEFF" <> "module Bom where\n\nx :: Int\nx = \"a\"\n", "status=ok mismatches=1"),
        ("LongLine", longLine, "status=ok mismatches=1"),
        ("ManyMismatches", many 150 (\i -> ["bad" <> num i <> " :: Int", "bad" <> num i <> " = \"s\""]) "ManyMismatches", "status=ok mismatches=150"),
        ("ManyHoles", many 40 (\i -> ["h" <> num i <> " :: Int -> Int", "h" <> num i <> " x = x + _"]) "ManyHoles", "status=ok holes=40"),
        ("BigModule", many 5000 (\i -> ["f" <> num i <> " :: Int -> Int", "f" <> num i <> " x = x + " <> num i]) "BigModule", "status=ok mismatches=0"),
        ("WideRecord", wideRecord, "status=ok mismatches=0"),
        ("BigSum", bigSum, "status=ok mismatches=0"),
        ("DeepNesting", deepNesting, "status=ok mismatches=1"),
        ("LongPipeline", longPipeline, "status=ok mismatches=0"),
        ("ManyImports", manyImports, "status=ok mismatches=0"),
        ("HugeLiteral", hugeLiteral, "status=ok mismatches=0"),
        ("ManyThreads", manyThreads, "status=ok mismatches=0")
      ]
    many :: Int -> (Int -> [Text]) -> Text -> Text
    many n f name = T.unlines (("module " <> name <> " where") : "" : concatMap f [0 .. n - 1])
    longLine =
      T.unlines
        [ "module LongLine where",
          "",
          "xs :: [Int]",
          "xs = [" <> T.intercalate "," (replicate 30000 "1") <> "]",
          "",
          "bad :: Int",
          "bad = \"s\""
        ]
    wideRecord =
      T.unlines
        [ "module WideRecord where",
          "",
          "data R = R",
          "  { " <> T.intercalate "\n  , " ["f" <> num i <> " :: Int" | i <- [0 .. 249 :: Int]],
          "  }",
          "  deriving (Show, Eq)"
        ]
    bigSum =
      T.unlines
        [ "module BigSum where",
          "",
          "data S",
          "  = " <> T.intercalate "\n  | " ["C" <> num i | i <- [0 .. 399 :: Int]],
          "  deriving (Show, Eq, Ord, Enum, Bounded)"
        ]
    deepNesting =
      T.unlines
        [ "module DeepNesting where",
          "",
          "x :: Int",
          "x = " <> T.replicate 200 "(" <> "\"s\"" <> T.replicate 200 ")"
        ]
    longPipeline =
      T.unlines
        [ "module LongPipeline where",
          "",
          "pipe :: Int -> Int",
          "pipe = " <> T.intercalate " . " (replicate 100 "(+ 1)")
        ]
    manyImports =
      T.unlines $
        "module ManyImports where"
          : ""
          : [ "import qualified " <> m
            | m <-
                [ "Data.List", "Data.Char", "Data.Maybe", "Data.Either", "Data.Function", "Data.Ord", "Data.Foldable",
                  "Data.Traversable", "Data.Monoid", "Data.Semigroup", "Data.Bits", "Data.Bool", "Data.Complex",
                  "Data.Functor", "Data.IORef", "Data.Ratio", "Data.String", "Data.Tuple", "Data.Word", "Data.Int",
                  "Control.Monad", "Control.Exception", "Control.Concurrent", "Control.Concurrent.MVar",
                  "Control.Concurrent.Chan", "Control.Concurrent.QSem", "Numeric", "System.IO", "System.Exit",
                  "System.Environment", "Text.Read", "Text.Printf", "Data.Coerce", "Data.Kind", "Data.Void",
                  "Data.Proxy", "Data.List.NonEmpty", "Data.Functor.Identity", "Data.Functor.Const",
                  "Data.Functor.Compose", "Control.Applicative", "Control.Arrow", "Control.Category",
                  "Control.Monad.ST", "Data.STRef", "Data.Unique", "Data.Version", "System.Timeout", "System.Mem",
                  "GHC.Generics", "GHC.TypeLits"
                ]
            ]
          <> ["", "x :: Int", "x = 1"]
    hugeLiteral =
      T.unlines
        [ "module HugeLiteral where",
          "",
          "s :: String",
          "s = \"" <> T.replicate 200000 "a" <> "\"",
          "",
          "n :: Integer",
          "n = " <> T.replicate 5000 "7"
        ]
    manyThreads =
      T.unlines $
        [ "module ManyThreads where",
          "",
          "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)",
          "",
          "spawn :: IO Int",
          "spawn = do"
        ]
          <> concat [["  m" <> num i <> " <- newEmptyMVar", "  _ <- forkIO (putMVar m" <> num i <> " (" <> num i <> " :: Int))"] | i <- [0 .. 199 :: Int]]
          <> ["  xs <- sequence [" <> T.intercalate ", " ["takeMVar m" <> num i | i <- [0 .. 199 :: Int]] <> "]", "  pure (sum xs)"]
