module Main (main) where

import HInsight.AcceptGhcSpec qualified
import HInsight.BoundarySpec qualified
import HInsight.ChainGhcSpec qualified
import HInsight.ChainSpec qualified
import HInsight.ChangeTypeGhcSpec qualified
import HInsight.ChangeTypeSpec qualified
import HInsight.CliSpec qualified
import HInsight.CoreGhcSpec qualified
import HInsight.CoreSpec qualified
import HInsight.EditSpec qualified
import HInsight.EnvironmentSpec qualified
import HInsight.ErrorSpec qualified
import HInsight.EvidenceSpec qualified
import HInsight.ExplanationSpec qualified
import HInsight.FlowSpec qualified
import HInsight.GhcEnvironmentSpec qualified
import HInsight.GhcSessionSpec qualified
import HInsight.GraphSpec qualified
import HInsight.HoleSpec qualified
import HInsight.IdentifierSpec qualified
import HInsight.InstanceSpec qualified
import HInsight.LimitSpec qualified
import HInsight.MoveGhcSpec qualified
import HInsight.MovePropSpec qualified
import HInsight.MoveSpec qualified
import HInsight.MoveVerifySpec qualified
import HInsight.ProjectSpec qualified
import HInsight.RefactorGhcSpec qualified
import HInsight.RefactorSpec qualified
import HInsight.ReportSpec qualified
import HInsight.SourceSpec qualified
import HInsight.SpliceGhcSpec qualified
import HInsight.SpliceSpec qualified
import HInsight.SuggestionSpec qualified
import HInsight.TraceSpec qualified
import HInsight.VerifySpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  HInsight.SourceSpec.spec
  HInsight.SuggestionSpec.spec
  HInsight.TraceSpec.spec
  HInsight.ChainSpec.spec
  HInsight.SpliceSpec.spec
  HInsight.CoreSpec.spec
  HInsight.ExplanationSpec.spec
  HInsight.EnvironmentSpec.spec
  HInsight.FlowSpec.spec
  HInsight.GraphSpec.spec
  HInsight.HoleSpec.spec
  HInsight.BoundarySpec.spec
  HInsight.EditSpec.spec
  HInsight.IdentifierSpec.spec
  HInsight.InstanceSpec.spec
  HInsight.ProjectSpec.spec
  HInsight.RefactorSpec.spec
  HInsight.ChangeTypeGhcSpec.spec
  HInsight.ChangeTypeSpec.spec
  HInsight.MoveGhcSpec.spec
  HInsight.MovePropSpec.spec
  HInsight.MoveVerifySpec.spec
  HInsight.MoveSpec.spec
  HInsight.VerifySpec.spec
  HInsight.ErrorSpec.spec
  HInsight.LimitSpec.spec
  HInsight.ReportSpec.spec
  HInsight.CliSpec.spec
  HInsight.GhcSessionSpec.spec
  HInsight.GhcEnvironmentSpec.spec
  HInsight.EvidenceSpec.spec
  HInsight.AcceptGhcSpec.spec
  HInsight.ChainGhcSpec.spec
  HInsight.SpliceGhcSpec.spec
  HInsight.CoreGhcSpec.spec
  HInsight.RefactorGhcSpec.spec
