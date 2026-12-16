-- |
-- Module      : HInsight
-- Description : Answers questions about Haskell code that need GHC's internals.
--
-- This facade is the public API: the handles that run GHC ('ghcInsight',
-- 'ghcDeep', 'ghcRefactor'), the values they take and the values they give
-- back. Every other module is implementation and may change without notice.
module HInsight
  ( -- * Inputs
    SourceFile,
    mkSourceFile,
    sourceFilePath,
    LibDir,
    mkLibDir,
    libDirPath,
    Environment,
    mkEnvironment,
    ComponentName,
    mkComponentName,
    ProjectRoot,
    mkProjectRoot,
    GhcFlag,
    mkGhcFlag,
    pinnedGhcVersion,

    -- * Running GHC
    ghcInsight,
    ghcInsightIn,
    ghcDeep,
    ghcDeepIn,
    ghcRefactor,

    -- * Limiting a call
    Limited (..),

    -- * Results
    Analysis (..),
    emptyAnalysis,
    Insight (..),
    Explanation (..),
    Context (..),
    Pipeline,
    FlowKind (..),
    StageText,
    unStageText,
    Stage (..),
    pipelineSpan,
    pipelineKind,
    pipelineStages,
    pipelineType,
    pipelineContext,
    renderPipeline,
    renderAnalysis,
    renderHoleReport,
    ProjectGraph,
    ModuleName,
    unModuleName,
    graphModules,
    graphImportCount,
    importsOf,
    dependencyOrder,
    importCycles,
    renderGraph,
    Identifier,
    mkIdentifier,
    unIdentifier,
    renderExplanation,
    UnresolvedInstance (..),
    InstanceText,
    unInstanceText,
    renderUnresolvedInstance,
    Suggested (..),
    Suggestion,
    HintKind (..),
    suggestionKind,
    suggestionText,
    renderSuggested,
    HoleReport (..),
    HoleFit (..),
    UseCount,
    mkUseCount,
    unUseCount,
    rankFits,

    -- * Questions that cost a second pass
    Deep (..),
    ChainView (..),
    Chains (..),
    emptyChains,
    Chain,
    chainSpan,
    chainView,
    chainSteps,
    chainOmitted,
    ChainStep,
    chainStepSpan,
    chainStepSummary,
    chainStepRaw,
    chainStepKindLevel,
    renderChain,
    renderChains,
    CoreDump (..),
    CoreSection (..),
    RuleFiring (..),
    Optimisation (..),
    CoreDetail (..),
    CoreRequest (..),
    MissedKind (..),
    MissedWarning (..),
    coreOnly,
    SectionKind (..),
    sectionKind,
    emptyCore,
    renderCore,
    Splices (..),
    emptySplices,
    Splice,
    SpliceKind (..),
    spliceSpan,
    spliceKind,
    spliceSource,
    splicePending,
    spliceResult,
    spliceRaw,
    renderSplice,
    renderSplices,

    -- * Positions
    Position,
    mkPosition,
    positionLine,
    positionColumn,
    Line,
    mkLine,
    unLine,
    Column,
    mkColumn,
    unColumn,
    Span,
    mkSpan,
    spanStart,
    spanEnd,
    spanContains,
    renderPosition,

    -- * Edits
    Edit,
    mkEdit,
    editFile,
    editSpan,
    editText,
    EditSet,
    mkEditSet,
    editSetEdits,
    EditError (..),
    applyEditSet,
    offsetOf,
    endOfText,
    renderEditError,
    acceptFit,
    ModuleAlias,
    mkModuleAlias,
    unModuleAlias,
    RefinementLevel,
    mkRefinementLevel,
    unRefinementLevel,
    Locality (..),

    -- * Refactoring
    Refactor (..),
    FunctionName,
    mkFunctionName,
    unFunctionName,
    TypeText,
    mkTypeText,
    unTypeText,
    VerifiedPlan,
    planEdits,
    planNotes,

    -- * Failures
    InsightError (..),
    DomainError (..),
    renderDomainError,
    EnvironmentError (..),
    RefactorError (..),
    SessionError (..),
    renderError,
    renderRefactorError,
  )
where

import HInsight.Analysis (Analysis (..), Insight (..), emptyAnalysis)
import HInsight.Chain (Chain, ChainStep, ChainView (..), Chains (..), chainOmitted, chainSpan, chainStepKindLevel, chainStepRaw, chainStepSpan, chainStepSummary, chainSteps, chainView, emptyChains, renderChain, renderChains)
import HInsight.Config (LibDir, libDirPath, mkLibDir)
import HInsight.Context (Context (..))
import HInsight.Core (CoreDetail (..), CoreDump (..), CoreRequest (..), CoreSection (..), MissedKind (..), MissedWarning (..), Optimisation (..), RuleFiring (..), SectionKind (..), coreOnly, emptyCore, renderCore, sectionKind)
import HInsight.Deep (Deep (..))
import HInsight.Edit (Edit, EditError (..), EditSet, applyEditSet, editFile, editSetEdits, editSpan, editText, endOfText, mkEdit, mkEditSet, offsetOf, renderEditError)
import HInsight.Environment (ComponentName, Environment, GhcFlag, ProjectRoot, mkComponentName, mkEnvironment, mkGhcFlag, mkProjectRoot, pinnedGhcVersion)
import HInsight.Error (DomainError (..), EnvironmentError (..), InsightError (..), RefactorError (..), SessionError (..), renderDomainError, renderError, renderRefactorError)
import HInsight.Explanation (Explanation (..), renderExplanation)
import HInsight.Flow (FlowKind (..), Pipeline, Stage (..), StageText, pipelineContext, pipelineKind, pipelineSpan, pipelineStages, pipelineType, renderPipeline, unStageText)
import HInsight.Ghc.Session (ghcDeep, ghcDeepIn, ghcInsight, ghcInsightIn, ghcRefactor)
import HInsight.Graph (ModuleName, ProjectGraph, dependencyOrder, graphImportCount, graphModules, importCycles, importsOf, renderGraph, unModuleName)
import HInsight.Hole (HoleFit (..), HoleReport (..), Locality (..), ModuleAlias, RefinementLevel, UseCount, acceptFit, mkModuleAlias, mkRefinementLevel, mkUseCount, rankFits, unModuleAlias, unRefinementLevel, unUseCount)
import HInsight.Identifier (Identifier, mkIdentifier, unIdentifier)
import HInsight.Instance (InstanceText, UnresolvedInstance (..), renderUnresolvedInstance, unInstanceText)
import HInsight.Limit (Limited (..))
import HInsight.Refactor (FunctionName, mkFunctionName, unFunctionName)
import HInsight.Refactor.Handle (Refactor (..))
import HInsight.Refactor.Verify (VerifiedPlan, planEdits, planNotes)
import HInsight.Report (renderAnalysis, renderHoleReport)
import HInsight.Source (Column, Line, Position, SourceFile, Span, mkColumn, mkLine, mkPosition, mkSourceFile, mkSpan, positionColumn, positionLine, renderPosition, sourceFilePath, spanContains, spanEnd, spanStart, unColumn, unLine)
import HInsight.Splice (Splice, SpliceKind (..), Splices (..), emptySplices, renderSplice, renderSplices, spliceKind, splicePending, spliceRaw, spliceResult, spliceSource, spliceSpan)
import HInsight.Suggestion (HintKind (..), Suggested (..), Suggestion, renderSuggested, suggestionKind, suggestionText)
import HInsight.TypeText (TypeText, mkTypeText, unTypeText)
