-- |
-- Module      : Main
-- Description : Run hinsight over extreme inputs, as one project or several, concurrently.
module Main (main) where

import Control.Monad (forM_, when)
import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import HInsight (mkLibDir, renderDomainError)
import HInsight.Tadka.Cli (Format (..))
import HInsight.Toolchain (findGhcLibDir, missingGhcMessage)
import Stress.Generate (fleetFiles, outlierFiles, writeFiles)
import Stress.Manifest (Case (..), discover, verdict)
import Stress.Pool (runPool)
import Stress.Render (render)
import Stress.Run (Outcome (..), Provider, cabalProvider, headerProvider, runCase)
import Stress.Summary (Summary, modeName)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout, utf8)
import Text.Read (readMaybe)

data Options = Options
  { optProjects :: [FilePath],
    optEnv :: Text,
    optJobs :: Int,
    optLimit :: Int,
    optRepeat :: Int,
    optRender :: Maybe Format,
    optAllModes :: Bool
  }

defaults :: Options
defaults = Options [] "header" 4 60 1 Nothing False

usage :: Text
usage =
  T.unlines
    [ "usage:",
      "  hinsight-stress generate --out DIR [--packages N] [--layers L] [--width W]",
      "  hinsight-stress outliers --out DIR",
      "  hinsight-stress run --project DIR [--project DIR ...]",
      "      [--env header|cabal] [--jobs N] [--limit SECONDS] [--repeat K]",
      "      [--render graphical|narratable|json] [--all-modes]",
      "",
      "generate writes a fleet of packages (one package is a single project);",
      "outliers writes extreme single files; run analyses every .hs file of every",
      "project, all at once, and checks the counts hinsight gives against each",
      "project's expectations.txt."
    ]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    ("generate" : rest) -> generate rest
    ("outliers" : rest) -> outliers rest
    ("run" : rest) -> either bad run (runOptions rest defaults)
    _ -> bad "no command"

bad :: Text -> IO a
bad why = TIO.hPutStrLn stderr (why <> "\n\n" <> usage) *> exitWith (ExitFailure 2)

flagValue :: String -> [String] -> Maybe String
flagValue name args = case dropWhile (/= name) args of
  (_ : v : _) -> Just v
  _ -> Nothing

intFlag :: String -> Int -> [String] -> Either Text Int
intFlag name def args = case flagValue name args of
  Nothing -> Right def
  Just v -> maybe (Left (T.pack name <> " needs a number, got " <> T.pack v)) Right (readMaybe v)

generate :: [String] -> IO ()
generate args = do
  out <- maybe (bad "generate needs --out DIR") pure (flagValue "--out" args)
  let sizes = (,,) <$> intFlag "--packages" 1 args <*> intFlag "--layers" 6 args <*> intFlag "--width" 8 args
  (p, l, w) <- either bad pure sizes
  let files = fleetFiles p l w
  writeFiles out files
  hPutStrLn stderr (show (M.size files) <> " files written to " <> out)

outliers :: [String] -> IO ()
outliers args = do
  out <- maybe (bad "outliers needs --out DIR") pure (flagValue "--out" args)
  writeFiles out outlierFiles
  hPutStrLn stderr (show (M.size outlierFiles) <> " files written to " <> out)

runOptions :: [String] -> Options -> Either Text Options
runOptions [] o = Right o
runOptions ("--project" : v : rest) o = runOptions rest o {optProjects = optProjects o <> [v]}
runOptions ("--env" : v : rest) o
  | v `elem` ["header", "cabal"] = runOptions rest o {optEnv = T.pack v}
  | otherwise = Left "--env is header or cabal"
runOptions ("--jobs" : v : rest) o = number "--jobs" v (\n -> o {optJobs = n}) rest
runOptions ("--limit" : v : rest) o = number "--limit" v (\n -> o {optLimit = n}) rest
runOptions ("--repeat" : v : rest) o = number "--repeat" v (\n -> o {optRepeat = n}) rest
runOptions ("--render" : v : rest) o = case v of
  "graphical" -> runOptions rest o {optRender = Just Graphical}
  "narratable" -> runOptions rest o {optRender = Just Narratable}
  "json" -> runOptions rest o {optRender = Just Json}
  _ -> Left "--render is graphical, narratable or json"
runOptions ("--all-modes" : rest) o = runOptions rest o {optAllModes = True}
runOptions (a : _) _ = Left ("unknown argument " <> T.pack a)

number :: String -> String -> (Int -> Options) -> [String] -> Either Text Options
number name v set rest = case readMaybe v of
  Just n | n >= 1 -> runOptions rest (set n)
  _ -> Left (T.pack name <> " needs a number of at least 1, got " <> T.pack v)

run :: Options -> IO ()
run o = do
  when (null (optProjects o)) (bad "run needs at least one --project DIR")
  found <- findGhcLibDir
  dir <- either (\e -> TIO.hPutStrLn stderr e *> exitWith (ExitFailure 2)) pure (maybe (Left missingGhcMessage) (first renderDomainError . mkLibDir) found)
  let provider :: Provider
      provider = if optEnv o == "cabal" then cabalProvider dir else headerProvider dir
  cases0 <- concat <$> mapM (discover (optEnv o)) (optProjects o)
  let cases = if optAllModes o then concatMap expand cases0 else cases0
      jobs = [(k, i, c) | (i, c) <- zip [0 :: Int ..] cases, k <- [1 .. optRepeat o]]
      total = length jobs
  hPutStrLn stderr (show (length cases) <> " cases, " <> show total <> " runs, " <> show (optJobs o) <> " at a time, env " <> T.unpack (optEnv o))
  results <- runPool (optJobs o) (const (pure ())) (\(k, i, c) -> (k,i,) <$> runCase (optLimit o) provider c) jobs
  let firsts = [out | (1, _, out) <- results]
      byCase = M.fromListWith (flip (<>)) [(i, [out]) | (_, i, out) <- results]
      unstable =
        [ outCase a
        | a : rest <- M.elems byCase,
          any ((/= outSummary a) . outSummary) rest
        ]
  forM_ firsts line
  let failures = [(outCase out, why) | out <- firsts, let why = verdict (outCase out) (outSummary out), not (null why)]
  forM_ failures $ \(c, why) -> TIO.hPutStrLn stderr ("FAIL " <> T.pack (caseRel c) <> ": " <> T.intercalate "; " why)
  forM_ unstable $ \c -> TIO.hPutStrLn stderr ("UNSTABLE " <> T.pack (caseRel c) <> " " <> modeName (caseMode c))
  problems <- maybe (pure []) (\f -> render f (sortOn (\out -> (caseFile (outCase out), modeName (caseMode (outCase out)))) firsts)) (optRender o)
  forM_ problems $ \p -> TIO.hPutStrLn stderr ("RENDER " <> p)
  hPutStrLn stderr (show (length firsts) <> " cases: " <> show (length failures) <> " differ from expectations, " <> show (length unstable) <> " unstable, " <> show (length problems) <> " not drawn (counts are counted by hinsight)")
  when (not (null failures) || not (null unstable) || not (null problems)) (exitWith (ExitFailure 1))

expand :: Case -> [Case]
expand c = case caseExpect c of
  Nothing -> [c {caseMode = m} | m <- [minBound .. maxBound]]
  Just _ -> [c]

line :: Outcome -> IO ()
line out = TIO.hPutStrLn stderr (T.unwords [T.justifyLeft 9 ' ' (modeName (caseMode c)), T.justifyLeft 56 ' ' (T.pack (caseRel c)), T.pack (show (round (outSeconds out * 10) :: Int)) <> "ds", render' (outSummary out)])
  where
    c = outCase out
    render' :: Summary -> Text
    render' = T.unwords . map (\(k, v) -> k <> "=" <> v) . M.toList
