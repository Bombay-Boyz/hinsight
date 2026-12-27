-- |
-- Module      : Stress.Run
-- Description : Run hinsight on one case, under a time limit, and say what happened.
module Stress.Run
  ( Provider,
    Handles (..),
    headerProvider,
    cabalProvider,
    Outcome (..),
    runCase,
  )
where

import Control.Exception (SomeException, try)
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTime)
import Data.Text (Text)
import Data.Text qualified as T
import HInsight
  ( Deep (..),
    Insight (..),
    InsightError,
    SourceFile,
    Limited (..),
    LibDir,
    Optimisation (..),
    ChainView (..),
    coreOnly,
    ghcDeep,
    ghcDeepIn,
    ghcInsight,
    ghcInsightIn,
    mkSourceFile,
    sourceFilePath,
    renderError,
    renderDomainError,
  )
import HInsight.Cabal (cabalEnvironment)
import Stress.Manifest (Case (..), Expectation (..))
import Stress.Summary (Mode (..), Payload (..), Summary, errorTag, failedSummary, summaryOf)

-- | Both capabilities, for one file.
data Handles = Handles {hInsight :: Insight IO, hDeep :: Deep IO}

-- | How to get hinsight's capabilities for a file.
type Provider = SourceFile -> IO (Either InsightError Handles)

-- | Place each file from its own header and path.
headerProvider :: LibDir -> Provider
headerProvider dir _ = pure (Right (Handles (ghcInsight dir) (ghcDeep dir)))

-- | Use the environment cabal reports for the file.
cabalProvider :: LibDir -> Provider
cabalProvider dir file = fmap build <$> cabalEnvironment (sourceFilePath file)
  where
    build env = Handles (ghcInsightIn dir env) (ghcDeepIn dir env)

-- | What running one case came to.
data Outcome = Outcome
  { outCase :: Case,
    outSummary :: Summary,
    outPayload :: Payload,
    -- | What hinsight or GHC said when the call failed; empty otherwise.
    outDetail :: Text,
    -- | Wall-clock seconds.
    outSeconds :: Double
  }

-- | Run the case, giving each hinsight call this many seconds. Nothing that
-- goes wrong stops the run: it becomes the case's summary.
runCase :: Int -> Provider -> Case -> IO Outcome
runCase seconds0 provider c = do
  start <- getMonotonicTime
  r <- try @SomeException go
  end <- getMonotonicTime
  let (summary, payload, detail) = case r of
        Right x -> x
        Left e -> (failedSummary "crashed", PNone, T.pack (show e))
  pure (Outcome c summary payload detail (end - start))
  where
    seconds = fromMaybe seconds0 (caseExpect c >>= expLimit)
    go = case mkSourceFile (caseFile c) of
      Left e -> pure (failedSummary "domain", PNone, renderDomainError e)
      Right file -> provider file >>= either failure (run file)
    failure e = pure (failedSummary (errorTag e), PNone, renderError e)
    run file (Handles i d) = do
      let insight = withinSeconds seconds i
          deep = withinSeconds seconds d
      case caseMode c of
        MAnalyse -> finish PAnalysis =<< analyseFile insight file
        MChains -> finish PChains =<< chainsFor deep WholeBinding file
        MSplices -> finish PSplices =<< splicesFor deep file
        MCore -> finish PCore =<< coreOf deep (coreOnly Unoptimised) file
    finish wrap = pure . either (\e -> (failedSummary (errorTag e), PNone, renderError e)) (\x -> let p = wrap x in (summaryOf p, p, ""))
