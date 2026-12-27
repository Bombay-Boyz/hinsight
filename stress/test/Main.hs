-- |
-- Module      : Main
-- Description : Tests of the stress harness itself: generator, manifest, pool.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket_)
import Control.Monad (forM_)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Stress.Generate (fleetFiles, outlierFiles, writeFiles)
import Stress.Manifest (Case (..), Expectation (..), discover, parseManifest, verdict)
import Stress.Pool (runPool)
import Stress.Summary (Mode (..), failedSummary, parseMode, modeName)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "fleetFiles" $ do
    it "is the same every time" $
      fleetFiles 3 4 5 `shouldBe` fleetFiles 3 4 5
    it "has a cabal.project that lists every package and pins GHC" $ do
      project <- must (M.lookup "cabal.project" (fleetFiles 3 2 2))
      T.lines project `shouldBe` ["packages:", "  pkg0", "  pkg1", "  pkg2", "with-compiler: ghc-9.10.3"]
    it "has one module per layer and place, a cabal file and a manifest per package, and a bridge for all but the first" $
      M.size (fleetFiles 3 4 5) `shouldBe` (2 + 3 * (1 + 20 + 1) + 2)
    it "puts faults only in the top layer" $ do
      let files = fleetFiles 1 3 5
          faulty = [path | (path, body) <- M.toList files, "\"text\"" `T.isInfixOf` body || "+ _" `T.isInfixOf` body]
      forM_ faulty $ \path -> path `shouldSatisfy` ("L2" `isIn`)
      length faulty `shouldBe` 2
    it "gives a single package no bridge" $
      filter ("Bridge" `isIn`) (M.keys (fleetFiles 1 3 3)) `shouldBe` []
    it "writes a manifest every line of which parses" $
      forM_ (M.toList (M.filterWithKey (\k _ -> "expectations.txt" `isIn` k) (fleetFiles 2 3 4))) $ \(_, body) ->
        parseManifest body `shouldSatisfy` either (const False) (not . null)
  describe "outlierFiles" $
    it "has a manifest that names only files it generates" $ do
      body <- must (M.lookup "expectations.txt" outlierFiles)
      expects <- either (\e -> expectationFailure (T.unpack e) *> pure []) pure (parseManifest body)
      forM_ expects $ \e -> M.member (expPath e) outlierFiles `shouldBe` True
  describe "parseManifest" $ do
    it "reads path, mode and keys, and skips comments" $
      parseManifest "# c\n\nA.hs | analyse | status=ok mismatches=2\n"
        `shouldBe` Right [Expectation "A.hs" MAnalyse Nothing Nothing [("status", "ok"), ("mismatches", "2")]]
    it "takes env out of the keys" $
      parseManifest "B.hs | core | env=cabal status=ok"
        `shouldBe` Right [Expectation "B.hs" MCore (Just "cabal") Nothing [("status", "ok")]]
    it "takes a time limit out of the keys" $
      parseManifest "C.hs | splices | limit=7 status=failed:timeout"
        `shouldBe` Right [Expectation "C.hs" MSplices Nothing (Just 7) [("status", "failed:timeout")]]
    it "refuses a limit that is not a number of seconds" $
      parseManifest "C.hs | splices | limit=soon" `shouldBe` Left "line 1: limit needs a number of seconds, got soon"
    it "names the line of a bad mode" $
      parseManifest "A.hs | fly | x=1" `shouldBe` Left "line 1: unknown mode fly"
    it "refuses a key without a value" $
      parseManifest "A.hs | core | oops" `shouldBe` Left "line 1: expected key=value, got oops"
    it "knows each mode by its name" $
      map (parseMode . modeName) [minBound .. maxBound] `shouldBe` map Just [minBound .. maxBound]
  describe "verdict" $ do
    let c = Case "/x/A.hs" "A.hs" MAnalyse (Just (Expectation "A.hs" MAnalyse Nothing Nothing [("status", "ok"), ("mismatches", "1")]))
    it "is empty when every listed key agrees" $
      verdict c (M.fromList [("status", "ok"), ("mismatches", "1"), ("holes", "9")]) `shouldBe` []
    it "says what differs" $
      verdict c (failedSummary "timeout")
        `shouldBe` ["status: expected ok, got failed:timeout (analyse)", "mismatches: expected 1, got (absent) (analyse)"]
    it "has nothing to say about a case with no expectation" $
      verdict c {caseExpect = Nothing} (failedSummary "x") `shouldBe` []
  describe "discover" $
    it "finds the manifest's cases for this environment and every other .hs file once" $
      withFolder "discover" $ \dir -> do
        writeFiles dir . M.fromList $
          [ ("A.hs", "module A where\n"),
            ("B.hs", "module B where\n"),
            ("sub/C.hs", "module C where\n"),
            (".hidden/D.hs", "module D where\n"),
            ("expectations.txt", "A.hs | analyse | status=ok\nA.hs | core | status=ok\nB.hs | chains | env=cabal status=ok\n")
          ]
        header <- discover "header" dir
        cabal <- discover "cabal" dir
        map (\c -> (caseRel c, caseMode c)) header
          `shouldBe` [("A.hs", MAnalyse), ("A.hs", MCore), ("sub/C.hs", MAnalyse)]
        map (\c -> (caseRel c, caseMode c)) cabal
          `shouldBe` [("A.hs", MAnalyse), ("A.hs", MCore), ("B.hs", MChains), ("sub/C.hs", MAnalyse)]
  describe "runPool" $ do
    it "returns results in the order of the items" $
      runPool 4 (const (pure ())) (\n -> threadDelay (1000 * (10 - n)) *> pure (n * n)) [1 .. 9 :: Int]
        `shouldReturn` map (^ (2 :: Int)) [1 .. 9]
    it "never runs more at once than it was given, and does run some at once" $ do
      running <- newMVar (0 :: Int)
      peak <- newMVar (0 :: Int)
      let job _ = bracket_ (enter running peak) (modifyMVar_ running (pure . subtract 1)) (threadDelay 20000)
      _ <- runPool 3 (const (pure ())) job [1 .. 12 :: Int]
      readMVar peak >>= \p -> p `shouldSatisfy` (\n -> n >= 2 && n <= 3)
    it "calls the done action once per item" $ do
      count <- newMVar (0 :: Int)
      _ <- runPool 4 (\() -> modifyMVar_ count (pure . (+ 1))) (const (pure ())) [1 .. 25 :: Int]
      readMVar count `shouldReturn` 25
    it "rethrows what a job throws" $
      runPool 2 (const (pure ())) (\n -> if n == (3 :: Int) then ioError (userError "boom") else pure n) [1 .. 5]
        `shouldThrow` anyIOException
  where
    isIn :: String -> String -> Bool
    isIn needle = T.isInfixOf (T.pack needle) . T.pack
    enter running peak = do
      now <- modifyMVar running (\n -> pure (n + 1, n + 1))
      modifyMVar_ peak (pure . max now)

withFolder :: String -> (FilePath -> IO a) -> IO a
withFolder name act = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("hinsight-stress-test-" <> name)
  bracket_ (createDirectoryIfMissing True dir) (removeDirectoryRecursive dir) (act dir)

must :: Maybe a -> IO a
must = maybe (expectationFailure "missing" *> fail "missing") pure
