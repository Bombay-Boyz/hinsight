-- |
-- Module      : Main
-- Description : Tutorial 4: plan a refactoring and read the plan; nothing is written.
module Main (main) where

import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Example.Setup (die', fileOrDie, libDirOrDie, orDie)
import HInsight
import HInsight.Error (renderDomainError)
import HInsight.Ghc.Session (ghcRefactor)
import HInsight.TypeText (mkTypeText)
import System.Environment (getArgs)
import Text.Read (readMaybe)

main :: IO ()
main =
  getArgs >>= \case
    ["extract", file, l1, c1, l2, c2, name] -> extract file (l1, c1) (l2, c2) (T.pack name)
    "move" : from : to : name : others -> move from to (T.pack name) others
    "retype" : file : name : wanted : others -> retype file (T.pack name) (T.pack wanted) others
    _ -> die' usage

usage :: Text
usage =
  T.unlines
    [ "usage: example-refactor extract FILE.hs LINE COL LINE COL NEWNAME",
      "       example-refactor move FROM.hs TO.hs NAME [OTHER.hs ...]",
      "       example-refactor retype FILE.hs NAME TYPE [OTHER.hs ...]"
    ]

extract :: FilePath -> (String, String) -> (String, String) -> Text -> IO ()
extract path from to name = do
  dir <- libDirOrDie
  file <- fileOrDie path
  selection <- span' from to
  function <- orDie renderRefactorError (mkFunctionName name)
  plan <- extractFunction (ghcRefactor dir) file selection function >>= orDie renderError
  report plan [file]

move :: FilePath -> FilePath -> Text -> [FilePath] -> IO ()
move fromPath toPath name others = do
  dir <- libDirOrDie
  from <- fileOrDie fromPath
  to <- fileOrDie toPath
  watched <- traverse fileOrDie others
  identifier <- orDie renderDomainError (mkIdentifier name)
  plan <- moveDefinition (ghcRefactor dir) from to identifier watched >>= orDie renderError
  report plan [from, to]

retype :: FilePath -> Text -> Text -> [FilePath] -> IO ()
retype path name wanted others = do
  dir <- libDirOrDie
  file <- fileOrDie path
  watched <- traverse fileOrDie others
  identifier <- orDie renderDomainError (mkIdentifier name)
  newType <- orDie renderDomainError (mkTypeText wanted)
  plan <- changeType (ghcRefactor dir) file identifier newType watched >>= orDie renderError
  report plan [file]

-- | A selection from line and column numbers as typed on a command line.
span' :: (String, String) -> (String, String) -> IO Span
span' (l1, c1) (l2, c2) = do
  start <- position l1 c1
  end <- position l2 c2
  orDie renderDomainError (mkSpan start end)
  where
    position :: String -> String -> IO Position
    position l c = case (readMaybe l, readMaybe c) of
      (Just line, Just column) -> orDie renderDomainError (mkPosition <$> mkLine line <*> mkColumn column)
      _ -> die' "a line and a column must be numbers"

-- | What GHC still rejects, then each changed file as the plan leaves it. The
-- plan is applied to the text in memory; no file is written.
report :: VerifiedPlan -> [SourceFile] -> IO ()
report plan files = do
  mapM_ (TIO.putStrLn . ("note: " <>)) (planNotes plan)
  texts <- traverse (\f -> (,) f <$> TIO.readFile (sourceFilePath f)) files
  changed <- orDie renderEditError (applyEditSet (`lookup` texts) (planEdits plan))
  mapM_ (\(f, t) -> TIO.putStrLn ("--- " <> T.pack (sourceFilePath f)) *> TIO.putStr t) (M.toList changed)
