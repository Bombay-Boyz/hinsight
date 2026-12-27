-- |
-- Module      : Stress.Summary
-- Description : What a run of hinsight on one file amounted to, as counted by hinsight.
module Stress.Summary
  ( Mode (..),
    modeName,
    parseMode,
    Summary,
    Payload (..),
    summaryOf,
    failedSummary,
    errorTag,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import HInsight
  ( Analysis (..),
    Chains (..),
    CoreDump (..),
    InsightError (..),
    Splices (..),
    graphModules,
  )
import HInsight.Error (SessionError (..))

-- | What hinsight is asked to do with a file.
data Mode = MAnalyse | MChains | MSplices | MCore
  deriving stock (Eq, Ord, Show, Enum, Bounded)

modeName :: Mode -> Text
modeName = \case
  MAnalyse -> "analyse"
  MChains -> "chains"
  MSplices -> "splices"
  MCore -> "core"

parseMode :: Text -> Maybe Mode
parseMode t = lookup t [(modeName m, m) | m <- [minBound .. maxBound]]

-- | Counts by name. Every count is one hinsight reports; nothing is inferred.
type Summary = Map Text Text

-- | The value hinsight returned, kept for drawing.
data Payload
  = PAnalysis Analysis
  | PChains Chains
  | PSplices Splices
  | PCore CoreDump
  | PNone

summaryOf :: Payload -> Summary
summaryOf = \case
  PAnalysis a ->
    ok
      [ ("mismatches", count (analysisMismatches a)),
        ("instances", count (analysisInstances a)),
        ("suggestions", count (analysisSuggestions a)),
        ("holes", count (analysisHoles a)),
        ("flows", count (analysisFlows a)),
        ("unexplained", num (analysisUnexplained a)),
        ("modules", count (graphModules (analysisGraph a)))
      ]
  PChains c -> ok [("chains", count (chainsFound c)), ("missing", num (chainsMissing c))]
  PSplices s ->
    ok
      [ ("splices", count (splicesFound s)),
        ("unread", num (splicesUnread s)),
        ("blocked", num (splicesBlocked s))
      ]
  PCore c ->
    ok
      [ ("sections", count (coreSections c)),
        ("rules", count (coreRules c)),
        ("missed", count (coreMissed c)),
        ("blocked", num (coreBlocked c))
      ]
  PNone -> M.empty
  where
    ok kvs = M.fromList (("status", "ok") : kvs)
    count :: [a] -> Text
    count = num . length
    num :: Int -> Text
    num = T.pack . show

failedSummary :: Text -> Summary
failedSummary tag = M.fromList [("status", "failed:" <> tag)]

-- | A short name for the way a call failed.
errorTag :: InsightError -> Text
errorTag = \case
  DomainFailure _ -> "domain"
  ExtractionFailure _ -> "extraction"
  EnvironmentFailure _ -> "environment"
  TraceFailure _ -> "trace"
  RefactorFailure _ -> "refactor"
  SessionFailure e -> case e of
    LibDirNotFound _ -> "libdir-not-found"
    SourceFileNotFound _ -> "source-not-found"
    GhcThrew _ _ -> "ghc-threw"
    TargetNotInGraph _ -> "target-not-in-graph"
    DependencyFailed _ _ -> "dependency-failed"
    CoreFailed _ _ -> "core-failed"
    TimedOut _ -> "timeout"
