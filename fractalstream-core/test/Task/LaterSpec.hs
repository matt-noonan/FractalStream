module Task.LaterSpec (spec) where

import Control.Concurrent
import Control.Concurrent.Async (replicateConcurrently)
import Control.Exception (ErrorCall(..), throwIO)
import Control.Monad (replicateM_, void)
import Data.IORef
import Task.Later
import Test.Hspec

spec :: Spec
spec = describe "something worked out later" $ do
  let counted = do
        n <- newIORef (0 :: Int)
        pure (n, atomicModifyIORef' n (\k -> (k + 1, ())) >> threadDelay 20000 >> pure 'x')

  it "is worked out once, however many need it" $ do
    (n, act) <- counted
    (m, act') <- counted
    here <- laterHere act
    behind <- laterBehind act'
    replicateConcurrently 5 (await here) >>= (`shouldBe` "xxxxx")
    replicateConcurrently 5 (await behind) >>= (`shouldBe` "xxxxx")
    (,) <$> readIORef n <*> readIORef m >>= (`shouldBe` (1, 1))

  it "in the background, isn't waited for past its time, counted from its start" $ do
    gate <- newEmptyMVar
    later <- laterBehind (readMVar gate >> pure 'x')
    awaitUntil 0.05 later >>= (`shouldBe` Nothing)
    resultSoFar later >>= (`shouldBe` Nothing)
    putMVar gate ()
    await later >>= (`shouldBe` 'x')
    awaitUntil 0 later >>= (`shouldBe` Just 'x')
    resultSoFar later >>= (`shouldBe` Just 'x')

  it "tells whoever asked, when it's done, or at once" $ do
    gate <- newEmptyMVar
    told <- newEmptyMVar
    later <- laterBehind (readMVar gate)
    void (awaitUntil 0 later)
    replicateM_ 2 (whenDone later (resultSoFar later >>= putMVar told))
    isEmptyMVar told >>= (`shouldBe` True)
    putMVar gate ()
    takeMVar told >>= (`shouldBe` Just ())
    takeMVar told >>= (`shouldBe` Just ())
    whenDone later (putMVar told Nothing)
    takeMVar told >>= (`shouldBe` Nothing)

  it "that fails, fails for whoever needs it, and tells them it's over" $ do
    later <- laterBehind (throwIO (ErrorCall "no") :: IO ())
    await later `shouldThrow` errorCall "no"
    await later `shouldThrow` errorCall "no"
    awaitUntil 1 later `shouldThrow` errorCall "no"
    told <- newEmptyMVar
    whenDone later (putMVar told ())
    takeMVar told
