-- |
-- Module      : Stress.Render
-- Description : Draw what hinsight found with Tadka, after all the work is done.
module Stress.Render (render) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8')
import Data.Text.IO qualified as TIO
import HInsight.Tadka
  ( chainFindings,
    findings,
    namedSource,
    renderAdaptError,
    renderChainExtras,
    renderExtras,
    renderSpliceExtras,
    spliceFindings,
  )
import HInsight.Tadka.Cli (Format (..))
import Stress.Manifest (Case (..))
import Stress.Run (Outcome (..))
import Stress.Summary (Payload (..))
import System.IO (stderr)
import Tadka qualified as Td

-- | Draw every outcome that has something to draw, in the order given, one
-- after another (never from several threads at once). Returns what could not
-- be drawn.
render :: Format -> [Outcome] -> IO [Text]
render format outcomes = concat <$> mapM one outcomes
  where
    config = Td.withTarget (target format) Td.defaultConfig
    one o = case outPayload o of
      PNone -> pure []
      PCore _ -> pure []
      payload -> do
        let c = outCase o
            name = caseRel c
        read' <- try @IOException (BS.readFile (caseFile c))
        case read' of
          Left e -> pure [T.pack name <> ": " <> T.pack (show e)]
          Right bytes -> case decodeUtf8' bytes of
            Left _ -> pure [T.pack name <> ": not valid UTF-8"]
            Right text -> case namedSource name text of
              Left e -> pure [T.pack name <> ": " <> renderAdaptError e]
              Right src -> draw name src payload
    draw name src = \case
      PAnalysis a -> go name (findings src a) (renderExtras a)
      PChains cs -> go name (chainFindings src cs) (renderChainExtras cs)
      PSplices s -> go name (spliceFindings src s) (renderSpliceExtras s)
      _ -> pure []
    go name found extras = case found of
      Left e -> pure [T.pack name <> ": " <> renderAdaptError e]
      Right drawn -> do
        mapM_ (Td.reportDiagnostic config) drawn
        case format of
          Json -> TIO.hPutStr stderr extras
          _ -> TIO.putStr extras
        pure []

target :: Format -> Td.Target
target = \case
  Graphical -> Td.TGraphical
  Narratable -> Td.TNarratable
  Json -> Td.TJson
