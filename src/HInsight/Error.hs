-- |
-- Module      : HInsight.Error
-- Description : The closed vocabulary of every way this package can fail.
--
-- This is the single place to see the whole universe of failures (Standard
-- 2.15). The top-level type is a closed sum of closed sums, one case per
-- pipeline stage (Standard 2.3): building domain values, running the GHC
-- session, and converting GHC's data into domain values.
--
-- A constructor is added only in the same change that makes it reachable
-- (Standard 1.5). 'DomainError' deliberately carries primitives rather than
-- domain types so that the domain modules can depend on this one without a
-- cycle.
module HInsight.Error
  ( InsightError (..),
    DomainError (..),
    TraceError (..),
    RefactorError (..),
    SessionError (..),
    ExtractionError (..),
    EnvironmentError (..),
    renderError,
    renderDomainError,
    renderEnvironmentError,
    renderTraceError,
    renderRefactorError,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

-- | Any failure of the package, tagged by the stage that produced it.
data InsightError
  = -- | A value failed its construction invariant.
    DomainFailure DomainError
  | -- | The GHC session could not be run or did not finish.
    SessionFailure SessionError
  | -- | GHC produced data that does not map onto a domain value.
    ExtractionFailure ExtractionError
  | -- | The project environment could not be applied to the GHC session.
    EnvironmentFailure EnvironmentError
  | -- | The typechecker trace could not be used.
    TraceFailure TraceError
  | -- | A refactoring was refused.
    RefactorFailure RefactorError
  deriving stock (Eq, Show)

-- | A smart constructor rejected its input. Raised by the pure domain layer.
data DomainError
  = -- | A file path was empty. Raised by 'HInsight.Source.mkSourceFile' and
    -- 'HInsight.Config.mkLibDir'; the field names which input it was.
    EmptyPath Text
  | -- | A line number was below 1. Raised by 'HInsight.Source.mkLine'.
    NonPositiveLine Int
  | -- | A column number was below 1. Raised by 'HInsight.Source.mkColumn'.
    NonPositiveColumn Int
  | -- | A span ended before it started: start line, start column, end line,
    -- end column. Raised by 'HInsight.Source.mkSpan'.
    SpanEndsBeforeStart Int Int Int Int
  | -- | A rendered type or identifier was empty or only whitespace. Raised by
    -- 'HInsight.TypeText.mkTypeText' and 'HInsight.Identifier.mkIdentifier' and
    -- 'HInsight.Flow.mkStageText' and 'HInsight.Graph.mkModuleName' and 'HInsight.Instance.mkInstanceText' and 'HInsight.Suggestion.mkSuggestion'; the field names
    -- which input it was.
    BlankText Text
  | -- | A divergence between two identical types was requested. Raised by
    -- 'HInsight.Explanation.mkDivergence'; carries the shared text.
    IdenticalDivergence Text
  | -- | A refinement level was negative. Raised by
    -- 'HInsight.Hole.mkRefinementLevel'.
    NegativeRefinement Int
  | -- | A use count was negative. Raised by 'HInsight.Hole.mkUseCount'.
    NegativeCount Int
  | -- | A pipeline was built with fewer than two stages. Raised by
    -- 'HInsight.Flow.mkPipeline'; carries the number given.
    TooFewStages Int
  | -- | A module was listed twice in a project graph. Raised by
    -- 'HInsight.Graph.mkProjectGraph'; carries the module name.
    DuplicateModule Text
  | -- | A module imports a module that is not in the project graph. Raised by
    -- 'HInsight.Graph.mkProjectGraph'; carries the importing module and the
    -- missing one.
    UnknownImport Text Text
  | -- | A project root was not an absolute path. Raised by
    -- 'HInsight.Environment.mkProjectRoot'; carries the path given.
    RelativeRoot FilePath
  | -- | A compiler flag was empty or held a NUL character. Raised by
    -- 'HInsight.Environment.mkGhcFlag'; carries the flag as given.
    InvalidFlag Text
  | -- | A compiler version was not dotted decimal numbers. Raised by
    -- 'HInsight.Environment.mkGhcVersion' and 'parseGhcVersion'; carries the
    -- text given.
    MalformedVersion Text
  | -- | A limit was below 1. Raised by 'HInsight.Trace.mkRecordLimit'; the
    -- first field names which limit, the second is the number given.
    NonPositiveLimit Text Int
  | -- | The text of an edit held a NUL character. Raised by
    -- 'HInsight.Edit.mkEdit'.
    EditTextHasNul
  | -- | Two edits of one file overlap: the line and column where each starts.
    -- Raised by 'HInsight.Edit.mkEditSet'.
    OverlappingEdits (Int, Int) (Int, Int)
  deriving stock (Eq, Show)

-- | A refactoring was refused. Raised by "HInsight.Refactor".
data RefactorError
  = -- | The new function's name is not a Haskell variable name.
    InvalidFunctionName Text
  | -- | A name the selection uses cannot be passed as an ordinary parameter.
    FreeVariableNotAVariable Text
  | -- | The new function's name is a name the selection uses, or one the
    -- declaration holding it mentions, where the call could be captured.
    NameClashesWithVariable Text
  | -- | The selection holds no text.
    EmptySelection
  | -- | The selection is not inside the declaration it was said to be in.
    SelectionNotInDeclaration
  | -- | The selection is not a position of the text it was made for.
    SelectionNotInText
  | -- | A line of the selection after its first is indented with a tab.
    SelectionHasTabIndent
  | -- | A line of the selection after its first would be left of the
    -- indentation a top-level binding allows once moved.
    SelectionLeavesLayout
  | -- | The selection is not exactly one expression of the program.
    SelectionNotAnExpression
  | -- | The file does not typecheck; the field is the number of errors.
    FileDoesNotCompile Int
  | -- | GHC rejected the result of the refactoring; the field is its first error.
    VerificationFailed Text
  | -- | The definition to move does not start at the first column of a line.
    NotATopLevelDefinition
  | -- | The module has no top-level definition of that name.
    DefinitionNotFound Text
  | -- | The definition has a type signature that is not directly above it.
    SignatureNotAdjacent
  | -- | The definition's type signature also declares other names.
    SignatureNamesOthers
  | -- | A pragma, warning, rule or annotation names the definition.
    HasPragmaOrAnnotation
  | -- | The definition uses these other names defined in its own module.
    UsesNamesOfItsModule [Text]
  | -- | The text after the module name is not a header GHC's layout allows
    -- this refactoring to place imports after.
    ModuleHeaderNotRecognised
  | -- | The target is the module the definition is already in.
    MoveToSameModule
  | -- | The target module already defines a name of that spelling.
    TargetAlreadyDefines Text
  deriving stock (Eq, Show)

-- | The typechecker trace could not be used. Raised by "HInsight.Trace".
newtype TraceError
  = -- | More records were wanted than the limit allows. The field is the
    -- limit. Nothing is truncated: no records are returned.
    TraceLimitExceeded Int
  deriving stock (Eq, Show)

-- | The GHC session failed. Raised by "HInsight.Ghc.Session".
data SessionError
  = -- | The GHC library directory does not exist.
    LibDirNotFound FilePath
  | -- | The file to analyse does not exist.
    SourceFileNotFound FilePath
  | -- | GHC (or the file system underneath it) threw while analysing a file.
    -- The first field is the file, the second the exception rendered by its
    -- own 'Show' instance.
    GhcThrew FilePath Text
  | -- | The file was not among the modules GHC found when it chased the
    -- file's imports. The field is the file. This should not happen for a file
    -- GHC accepted as a target.
    TargetNotInGraph FilePath
  | -- | A module the file imports from its own project did not compile, so the
    -- file was not analysed. The first field is the file; the second is what
    -- GHC reported, on one line.
    DependencyFailed FilePath Text
  | -- | The file typechecked, but GHC then failed to make its Core. The first
    -- field is the file; the second is what GHC reported, on one line.
    CoreFailed FilePath Text
  | -- | The call did not finish within the time limit it was given, in
    -- seconds (see "HInsight.Limit").
    TimedOut Int
  deriving stock (Eq, Show)

-- | GHC's data could not be turned into a domain value.
data ExtractionError
  = -- | A value reported by GHC (a span, a type, an identifier or a level)
    -- violated its construction invariant. The path is the file it was
    -- reported in.
    InvalidFromGhc FilePath DomainError
  deriving stock (Eq, Show)

-- | A project environment could not be used. Raised by
-- "HInsight.Environment" and "HInsight.Ghc.Environment".
data EnvironmentError
  = -- | The environment was captured for another compiler than the one this
    -- package supports. Interface files and package databases of another GHC
    -- cannot be read. The first field is the version found, the second the
    -- version supported.
    CompilerMismatch Text Text
  | -- | GHC refused a flag of the environment, for example one with a value it
    -- cannot read. The field is GHC's message, on one line.
    FlagRejected Text
  | -- | GHC does not know some of the environment's flags, so they were not
    -- applied. The field lists them.
    UnrecognisedArguments [Text]
  | -- | No cabal project was found above the file. The field is the file.
    NoCabalProject FilePath
  | -- | Cabal, or the tool that asks it for a component's flags, failed. The
    -- field is what it reported, on one line.
    CaptureFailed Text
  deriving stock (Eq, Show)

-- | A message that names the specific thing that failed and where.
renderError :: InsightError -> Text
renderError = \case
  DomainFailure e -> renderDomainError e
  SessionFailure e -> renderSession e
  ExtractionFailure e -> renderExtraction e
  EnvironmentFailure e -> renderEnvironmentError e
  TraceFailure e -> renderTraceError e
  RefactorFailure e -> renderRefactorError e

-- | Render a 'DomainError'.
renderDomainError :: DomainError -> Text
renderDomainError = \case
  EmptyPath what -> "the " <> what <> " path is empty"
  NonPositiveLine n -> "line number " <> tshow n <> " is below 1; lines start at 1"
  NonPositiveColumn n -> "column number " <> tshow n <> " is below 1; columns start at 1"
  SpanEndsBeforeStart l1 c1 l2 c2 ->
    "span ends before it starts: start "
      <> pos l1 c1
      <> ", end "
      <> pos l2 c2
  BlankText what -> "the " <> what <> " is empty or only whitespace"
  IdenticalDivergence t -> "cannot diverge: both types are identical (" <> t <> ")"
  NegativeRefinement n -> "refinement level " <> tshow n <> " is negative"
  NegativeCount n -> "use count " <> tshow n <> " is negative"
  TooFewStages n -> "a pipeline needs at least 2 stages but was given " <> tshow n
  DuplicateModule m -> "module " <> m <> " is listed twice in the project graph"
  UnknownImport m missing -> "module " <> m <> " imports " <> missing <> ", which is not in the project graph"
  RelativeRoot p -> "the project root " <> T.pack p <> " is not an absolute path"
  InvalidFlag f -> "the compiler flag " <> T.pack (show f) <> " is empty or contains a NUL character"
  MalformedVersion v -> "the compiler version " <> T.pack (show v) <> " is not dotted decimal numbers such as 9.10.3"
  NonPositiveLimit what n -> "the " <> what <> " is " <> tshow n <> "; it must be at least 1"
  EditTextHasNul -> "the text of an edit holds a NUL character"
  OverlappingEdits (l1, c1) (l2, c2) -> "the edits starting at " <> pos l1 c1 <> " and " <> pos l2 c2 <> " overlap"
  where
    pos :: Int -> Int -> Text
    pos l c = tshow l <> ":" <> tshow c

renderSession :: SessionError -> Text
renderSession = \case
  LibDirNotFound p -> "the GHC library directory does not exist: " <> T.pack p
  SourceFileNotFound p -> "the file to analyse does not exist: " <> T.pack p
  GhcThrew p msg -> "GHC threw while analysing " <> T.pack p <> ": " <> msg
  TargetNotInGraph p -> "GHC did not list " <> T.pack p <> " among the modules it found for it"
  DependencyFailed p why ->
    "a module imported by " <> T.pack p <> " did not compile, so it was not analysed: " <> why
  CoreFailed p why -> "GHC could not make the Core of " <> T.pack p <> ": " <> why
  TimedOut secs -> "the analysis did not finish within " <> tshow secs <> " seconds and was stopped"

renderExtraction :: ExtractionError -> Text
renderExtraction = \case
  InvalidFromGhc p e -> "GHC reported an unusable value in " <> T.pack p <> ": " <> renderDomainError e

tshow :: Int -> Text
tshow = T.pack . show

-- | Render an 'EnvironmentError'.
renderEnvironmentError :: EnvironmentError -> Text
renderEnvironmentError = \case
  CompilerMismatch found expected ->
    "the project environment was captured for GHC "
      <> found
      <> " but this package supports only GHC "
      <> expected
      <> "; rebuild the project with ghc-"
      <> expected
  FlagRejected why -> "GHC refused a flag of the project environment: " <> why
  UnrecognisedArguments args ->
    "GHC does not know these flags of the project environment: " <> T.intercalate " " args
  NoCabalProject file ->
    "no cabal.project or .cabal file was found above " <> T.pack file
  CaptureFailed why -> "asking cabal for the project's compiler flags failed: " <> why

-- | Render a 'TraceError'.
renderTraceError :: TraceError -> Text
renderTraceError = \case
  TraceLimitExceeded n ->
    "the trace holds more than "
      <> tshow n
      <> " relevant records, so none are shown rather than a truncated part of it"

-- | Render a 'RefactorError'.
renderRefactorError :: RefactorError -> Text
renderRefactorError = \case
  InvalidFunctionName n -> "the name " <> T.pack (show n) <> " is not a Haskell function name"
  FreeVariableNotAVariable n -> "the selection uses " <> n <> ", which is not a variable name and cannot be passed as a parameter"
  NameClashesWithVariable n -> "the new function name " <> n <> " is also a name the selection uses; choose another name"
  EmptySelection -> "the selection is empty"
  SelectionNotInDeclaration -> "the selection is not inside the declaration it was said to be in"
  SelectionNotInText -> "the selection is not a position of the text; the file changed after it was read"
  SelectionHasTabIndent -> "a line of the selection after the first is indented with a tab; indent it with spaces"
  SelectionLeavesLayout -> "a line of the selection after the first would be indented too little once the code is moved to the top level"
  SelectionNotAnExpression -> "the selection is not exactly one expression"
  FileDoesNotCompile n -> "the file does not typecheck (" <> tshow n <> " errors); fix them before refactoring"
  VerificationFailed why -> "GHC rejected the result of the refactoring: " <> why
  NotATopLevelDefinition -> "the definition does not start at the first column of a line, so it is not a top-level definition"
  DefinitionNotFound n -> "the module has no top-level definition named " <> n
  SignatureNotAdjacent -> "the definition's type signature is not directly above it; put them together first"
  SignatureNamesOthers -> "the definition's type signature also declares other names; give it a signature of its own first"
  HasPragmaOrAnnotation -> "a pragma, warning, rule or annotation names the definition, and moving would leave it behind"
  UsesNamesOfItsModule ns -> "the definition uses " <> T.intercalate ", " ns <> ", defined in its own module; moving it would need a cyclic import"
  ModuleHeaderNotRecognised -> "the module header is not in a form this refactoring can place imports after"
  MoveToSameModule -> "the target is the module the definition is already in"
  TargetAlreadyDefines n -> "the target module already defines " <> n
