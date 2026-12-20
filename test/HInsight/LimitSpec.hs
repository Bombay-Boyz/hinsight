module HInsight.LimitSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, finally, throwIO, try)
import Control.Monad (void)
import HInsight.Analysis (Insight (..))
import HInsight.Chain (ChainView (..))
import HInsight.Core (Optimisation (..), coreOnly)
import HInsight.Deep (Deep (..))
import HInsight.Error (DomainError (..), InsightError (..), SessionError (..))
import HInsight.Identifier (mkIdentifier)
import HInsight.Limit (Limited (..))
import HInsight.Refactor (mkFunctionName)
import HInsight.Refactor.Handle (Refactor (..))
import HInsight.Source (mkColumn, mkLine, mkPosition, mkSourceFile, mkSpan)
import HInsight.Support (ok)
import HInsight.TypeText (mkTypeText)
import System.Timeout (timeout)
import Test.Hspec

-- | What a call that finishes in time answers; the specs compare it, not the
-- value a real call would give.
answer :: InsightError
answer = DomainFailure (NonPositiveLimit "limit" 0)

stopped :: Int -> Either InsightError ()
stopped = Left . SessionFailure . TimedOut

-- | The shape of the answer, whatever the value in it.
shape :: Either InsightError a -> Either InsightError ()
shape = void

-- | A call that finishes at once with 'answer'.
prompt :: IO (Either InsightError a)
prompt = pure (Left answer)

-- | A call that does not return in any time a spec waits.
hanging :: IO (Either InsightError a)
hanging = threadDelay 600000000 >> prompt

-- | Run the actions at the same time and collect their results in order.
together :: [IO a] -> IO [a]
together actions = do
  boxes <- mapM (const newEmptyMVar) actions
  mapM_ (\(act, box) -> forkIO (act >>= putMVar box)) (zip actions boxes)
  mapM takeMVar boxes

deepOf :: (forall a. IO (Either InsightError a)) -> Deep IO
deepOf act = Deep {chainsFor = \_ _ -> act, splicesFor = const act, coreOf = \_ _ -> act}

refactorOf :: (forall a. IO (Either InsightError a)) -> Refactor IO
refactorOf act =
  Refactor
    { extractFunction = \_ _ _ -> act,
      moveDefinition = \_ _ _ _ -> act,
      changeType = \_ _ _ _ -> act
    }

spec :: Spec
spec = describe "withinSeconds" $ do
  file <- runIO (ok (mkSourceFile "A.hs"))
  line <- runIO (ok (mkLine 1))
  column <- runIO (ok (mkColumn 1))
  let at = mkPosition line column
  selection <- runIO (ok (mkSpan at at))
  function <- runIO (ok (mkFunctionName "f"))
  name <- runIO (ok (mkIdentifier "f"))
  written <- runIO (ok (mkTypeText "Int"))
  let request = coreOnly Unoptimised
  describe "an Insight" $ do
    it "gives the answer of a call that finishes in time" $ do
      r <- analyseFile (withinSeconds 5 (Insight (const prompt))) file
      shape r `shouldBe` Left answer
    it "stops a call that does not finish, counting at least one second, and tells it to stop" $ do
      finished <- newEmptyMVar
      r <- analyseFile (withinSeconds 0 (Insight (const (hanging `finally` putMVar finished ())))) file
      shape r `shouldBe` stopped 1
      timeout 10000000 (takeMVar finished) `shouldReturn` Just ()
    it "lets an exception of the call reach the caller" $ do
      r <- try (analyseFile (withinSeconds 5 (Insight (\_ -> throwIO (userError "boom")))) file)
      case r of
        Left e -> show (e :: IOException) `shouldBe` "user error (boom)"
        Right _ -> expectationFailure "the exception was swallowed"
  describe "a Deep" $ do
    it "gives the answer of each call that finishes in time" $ do
      let limited = withinSeconds 5 (deepOf prompt)
      rs <-
        together
          [ shape <$> chainsFor limited FollowingVariables file,
            shape <$> splicesFor limited file,
            shape <$> coreOf limited request file
          ]
      rs `shouldBe` replicate 3 (Left answer)
    it "stops chainsFor, splicesFor and coreOf alike" $ do
      let limited = withinSeconds 1 (deepOf hanging)
      rs <-
        together
          [ shape <$> chainsFor limited FollowingVariables file,
            shape <$> splicesFor limited file,
            shape <$> coreOf limited request file
          ]
      rs `shouldBe` replicate 3 (stopped 1)
  describe "a Refactor" $ do
    it "gives the answer of each call that finishes in time" $ do
      let limited = withinSeconds 5 (refactorOf prompt)
      rs <-
        together
          [ shape <$> extractFunction limited file selection function,
            shape <$> moveDefinition limited file file name [],
            shape <$> changeType limited file name written []
          ]
      rs `shouldBe` replicate 3 (Left answer)
    it "stops extractFunction, moveDefinition and changeType alike" $ do
      let limited = withinSeconds 1 (refactorOf hanging)
      rs <-
        together
          [ shape <$> extractFunction limited file selection function,
            shape <$> moveDefinition limited file file name [],
            shape <$> changeType limited file name written []
          ]
      rs `shouldBe` replicate 3 (stopped 1)
