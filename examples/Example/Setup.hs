-- |
-- Module      : Example.Setup
-- Description : The few lines every tutorial program shares: find GHC, read an argument, stop with a message.
module Example.Setup
  ( libDirOrDie,
    fileOrDie,
    orDie,
    die',
  )
where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import HInsight (LibDir, SourceFile, mkLibDir, mkSourceFile)
import HInsight.Error (renderDomainError)
import HInsight.Toolchain (findGhcLibDir, missingGhcMessage)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

-- | The library folder of GHC 9.10.3, found as the demo program finds it.
libDirOrDie :: IO LibDir
libDirOrDie = do
  found <- findGhcLibDir
  orDie id (maybe (Left missingGhcMessage) (first renderDomainError . mkLibDir) found)

-- | A source file named by a path.
fileOrDie :: FilePath -> IO SourceFile
fileOrDie path = orDie renderDomainError (mkSourceFile path)

-- | The value, or the reason it could not be had, said once before stopping.
orDie :: (e -> Text) -> Either e a -> IO a
orDie render = either (die' . render) pure

-- | Say why on standard error and stop with a failure.
die' :: Text -> IO a
die' why = TIO.hPutStrLn stderr why *> exitWith (ExitFailure 1)
