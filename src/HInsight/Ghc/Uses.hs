-- |
-- Module      : HInsight.Ghc.Uses
-- Description : How often a module's source writes each name in an expression.
--
-- A count made by hinsight over what GHC typechecked; GHC does not give one.
module HInsight.Ghc.Uses
  ( UseKey,
    countUses,
    withUses,
  )
where

import Data.Data (Data, cast, gmapQ)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import GHC.Hs (FieldOcc (..), GhcRn, HsExpr (..))
import GHC.Parser.Annotation (locA)
import GHC.Types.Name (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan (..))
import GHC.Unit.Module (moduleName, moduleNameString)
import HInsight.Ghc.HoleCapture (CapturedFit (..), CapturedHole (..))

-- | A name that belongs to a module: the module, and the name in it.
type UseKey = (String, String)

-- | The number of places each module-level name is written in an expression
-- below a node: as a variable, as a constructor (applied, or named in a record
-- construction), or as a record selector, in the renamed program. The field
-- names of a record construction or update are not counted. The renamer gives a name the source place it was
-- written at and gives a name GHC adds itself (the bind of a @do@, the
-- conversion of a literal) none, so only written names are counted. Patterns
-- and types are not counted.
countUses :: (Data a) => a -> Map UseKey Int
countUses x = M.fromListWith (+) (references x)

references :: (Data a) => a -> [(UseKey, Int)]
references x = here <> concat (gmapQ references x)
  where
    here :: [(UseKey, Int)]
    here = case (cast x :: Maybe (HsExpr GhcRn)) of
      Just (HsVar _ (L loc n)) | written (locA loc) -> keyed n
      Just (HsRecSel _ (FieldOcc sel (L loc _))) | written (locA loc) -> keyed sel
      Just (RecordCon _ (L loc con) _) | written (locA loc) -> keyed con
      _ -> []
    written :: SrcSpan -> Bool
    written = \case
      RealSrcSpan _ _ -> True
      _ -> False
    keyed :: Name -> [(UseKey, Int)]
    keyed n = [((moduleNameString (moduleName m), occNameString (nameOccName n)), 1) | Just m <- [nameModule_maybe n]]

-- | Put each fit's count in: a fit of a module-level name gets its count,
-- which is none when nothing refers to it; any other fit gets no count.
withUses :: Map UseKey Int -> CapturedHole -> CapturedHole
withUses counts hole = hole {capturedHoleFits = map counted (capturedHoleFits hole)}
  where
    counted :: CapturedFit -> CapturedFit
    counted fit = fit {capturedFitUses = (\key -> M.findWithDefault 0 key counts) <$> capturedFitKey fit}
