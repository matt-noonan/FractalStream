module Task.PaceSpec (spec) where

import Control.Concurrent
import Control.Concurrent.Async (forConcurrently_)
import Control.Monad (forM_)
import Data.IORef
import Task.Pace
import Test.Hspec

spec :: Spec
spec = do
  describe "replacing a render" $ do
    let at elapsed = RenderProgress False False elapsed
    it "waits for nothing once it's finished" $ forM_ [NewView, NewParameters] $ \c ->
      mayReplace (Patience 0.1 0.1) c (RenderProgress True True 0) `shouldBe` True
    it "of a view, waits a tenth of a second, and until it's covered, or three" $ do
      map (mayReplace (Patience 0.1 0.1) NewView . at) [0.1, 0.2, 0.3] `shouldBe` [False, False, True]
      map (\t -> mayReplace (Patience 0.1 0.1) NewView (RenderProgress False True t)) [0.05, 0.1] `shouldBe` [False, True]
    it "of parameters, waits until it's covered, or half a second" $ do
      map (mayReplace (Patience 0.1 0.1) NewParameters . at) [0.1, 0.4, 0.5] `shouldBe` [False, False, True]
      map (\t -> mayReplace (Patience 0.1 0.1) NewParameters (RenderProgress False True t)) [0.05, 0.1] `shouldBe` [False, True]
      mayReplace (Patience 0.1 0) NewParameters (RenderProgress False True 0.01) `shouldBe` True

  describe "a pace" $ do
    it "has bigger pieces the faster it draws" $
      [ pieceFactor pieceTime p 64 1 | p <- [Nothing, Just 1e-8, Just 1e-6, Just 1e-4] ] `shouldBe` [2, 4, 2, 1]
    it "counts a smoothed piece's samples" $
      [ pieceFactor pieceTime (Just 4e-7) 64 n | n <- [1, 4] ] `shouldBe` [4, 2]
    it "sends less ahead the slower it draws" $
      samplesAhead (Just 1e-6) `shouldBe` Just 100000
    it "is the last renders'" $ do
      p <- newPace
      readPace p >>= (`shouldBe` Nothing)
      notePace p 1000 1
      notePace p 0 1
      readPace p >>= (`shouldBe` Just 0.001)
      notePace p 1000 3
      readPace p >>= (`shouldBe` Just 0.002)

  describe "a gate" $ do
    let most limit size = do
          gate <- newGate limit
          now <- newIORef (0 :: Int)
          peak <- newIORef 0
          done <- newIORef (0 :: Int)
          forConcurrently_ [1 .. 24 :: Int] $ \_ -> throughGate gate size $ do
            n <- atomicModifyIORef' now (\n -> (n + 1, n + 1))
            atomicModifyIORef' peak (\m -> (max m n, ()))
            threadDelay 1000
            atomicModifyIORef' now (\k -> (k - 1, ()))
            atomicModifyIORef' done (\k -> (k + 1, ()))
          (,) <$> readIORef peak <*> readIORef done
    it "keeps to its limit, and lets everything through" $ do
      (peak, done) <- most (Just 40) 10
      done `shouldBe` 24
      peak `shouldSatisfy` (<= 4)
    it "always lets two through" $ do
      (peak, done) <- most (Just 1) 10
      done `shouldBe` 24
      peak `shouldSatisfy` (<= 2)
    it "keeps no one waiting, without a limit" $ most Nothing 10 >>= \(_, done) -> done `shouldBe` 24
