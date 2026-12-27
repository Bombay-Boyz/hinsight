-- |
-- Module      : Stress.Manifest
-- Description : What is expected of hinsight on a file, and cases found in a project folder.
module Stress.Manifest
  ( Case (..),
    Expectation (..),
    parseManifest,
    discover,
    verdict,
    manifestName,
  )
where

import Control.Monad (filterM, forM)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Stress.Summary (Mode (..), Summary, modeName, parseMode)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute)
import System.FilePath (takeExtension, (</>))

-- | One line of a manifest: @path | mode | key=value ...@. Only the listed
-- keys are compared. @env=cabal@ restricts the line to runs in a cabal
-- environment, and @limit=N@ gives that case its own time limit in seconds.
data Expectation = Expectation
  { expPath :: FilePath,
    expMode :: Mode,
    expEnvOnly :: Maybe Text,
    expLimit :: Maybe Int,
    expKeys :: [(Text, Text)]
  }
  deriving stock (Eq, Show)

-- | A file to run hinsight on, in one mode.
data Case = Case
  { caseFile :: FilePath,
    caseRel :: FilePath,
    caseMode :: Mode,
    caseExpect :: Maybe Expectation
  }
  deriving stock (Eq, Show)

-- | The name of the manifest file in a project folder.
manifestName :: FilePath
manifestName = "expectations.txt"

parseManifest :: Text -> Either Text [Expectation]
parseManifest = traverse line . filter keep . zip [1 :: Int ..] . T.lines
  where
    keep (_, l) = not (T.null (T.strip l)) && not ("#" `T.isPrefixOf` T.strip l)
    line (n, l) = case map T.strip (T.splitOn "|" l) of
      [p, m, kvs] -> build n p m kvs
      [p, m] -> build n p m ""
      _ -> Left (here n <> "expected: path | mode | key=value ...")
    build n p m kvs = do
      mode <- maybe (Left (here n <> "unknown mode " <> m)) Right (parseMode m)
      pairs <- traverse (pair n) (T.words kvs)
      limit <- traverse (seconds n) (lookup "limit" pairs)
      pure (Expectation (T.unpack p) mode (lookup "env" pairs) limit (filter ((`notElem` ["env", "limit"]) . fst) pairs))
    seconds n v = case reads (T.unpack v) of
      [(s, "")] | s >= 1 -> Right s
      _ -> Left (here n <> "limit needs a number of seconds, got " <> v)
    pair n w = case T.breakOn "=" w of
      (k, v) | not (T.null v) && not (T.null k) -> Right (k, T.drop 1 v)
      _ -> Left (here n <> "expected key=value, got " <> w)
    here n = "line " <> T.pack (show n) <> ": "

-- | The cases of a project folder: every manifest line (for the environment
-- being run), and every other @.hs@ file once, in analyse mode.
discover :: Text -> FilePath -> IO [Case]
discover env dir0 = do
  dir <- makeAbsolute dir0
  files <- haskellFiles dir ""
  let manifest = dir </> manifestName
  has <- doesFileExist manifest
  expects <-
    if has
      then TIO.readFile manifest >>= either (fail . ((manifest <> ": ") <>) . T.unpack) pure . parseManifest
      else pure []
  let applies e = maybe True (== env) (expEnvOnly e)
      listed = S.fromList (map expPath expects)
  existing <- filterM (doesFileExist . (dir </>) . expPath) expects
  case filter (`notElem` existing) expects of
    [] -> pure ()
    missing -> fail (manifest <> " names files that do not exist: " <> unwords (map expPath missing))
  let fromManifest = [Case (dir </> expPath e) (expPath e) (expMode e) (Just e) | e <- expects, applies e]
      others = [Case (dir </> f) f MAnalyse Nothing | f <- files, not (S.member f listed)]
  pure (fromManifest <> others)

haskellFiles :: FilePath -> FilePath -> IO [FilePath]
haskellFiles root rel = do
  names <- sort <$> listDirectory (root </> rel)
  fmap concat . forM names $ \n -> do
    let r = if null rel then n else rel </> n
    isDir <- doesDirectoryExist (root </> r)
    if isDir
      then if skipped n then pure [] else haskellFiles root r
      else pure [r | takeExtension n == ".hs"]
  where
    skipped n = "." `isPrefixOf` n || n == "dist-newstyle"

-- | The ways a summary differs from what was expected; empty when it agrees.
verdict :: Case -> Summary -> [Text]
verdict c s = case caseExpect c of
  Nothing -> []
  Just e -> mapMaybe differs (expKeys e)
  where
    differs (k, want) =
      let got = M.findWithDefault "(absent)" k s
       in if got == want
            then Nothing
            else Just (k <> ": expected " <> want <> ", got " <> got <> " (" <> modeName (caseMode c) <> ")")
