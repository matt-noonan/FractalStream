{- |
Module      : Task.Later
Description : Work done once, when it's first needed, perhaps in the background
-}
module Task.Later
  ( Later
  , laterHere
  , laterBehind
  , await
  , awaitUntil
  , resultSoFar
  , whenDone
  ) where

import FractalStream.Prelude

import Control.Concurrent (forkIOWithUnmask, threadDelay)
import Control.Concurrent.MVar
import Control.Exception (SomeException, mask_, throwIO, try)
import GHC.Clock (getMonotonicTime)

-- | Something worked out once, when it's first needed.
data Later a = Here (MVar (Maybe a)) (IO a) | Behind (MVar (Progress a)) (IO a)

data Progress a
  = NotStarted
  | Started Double (MVar (Either SomeException a)) (Maybe [IO ()])
    -- ^ when, what it's put in when it's done, and what to do then (until
    --   it is)

-- | Worked out by whoever first needs it (others wait for them).
laterHere :: IO a -> IO (Later a)
laterHere act = flip Here act <$> newMVar Nothing

-- | Worked out on a thread of its own, started by whoever first needs it.
-- (One that fails does so for everyone who needs it.)
laterBehind :: IO a -> IO (Later a)
laterBehind act = flip Behind act <$> newMVar NotStarted

-- | It, however long it takes.
await :: Later a -> IO a
await = \case
  Here v act -> modifyMVar v $ \case
    Just r -> pure (Just r, r)
    Nothing -> act <&> \r -> (Just r, r)
  Behind v act -> start v act >>= \(_, done) -> readMVar done >>= either throwIO pure

-- | It, if it's done by this long (in seconds) after it was started (which
-- this does, if nobody has); one that isn't done in the background is
-- waited for.
awaitUntil :: Double -> Later a -> IO (Maybe a)
awaitUntil patience = \case
  l@(Here _ _) -> Just <$> await l
  Behind v act -> start v act >>= \(since, done) ->
    let wait = tryReadMVar done >>= \case
          Just r -> Just <$> either throwIO pure r
          Nothing -> do
            now <- getMonotonicTime
            if now - since >= patience then pure Nothing else threadDelay 5000 >> wait
    in wait

-- | It, if it's been worked out.
resultSoFar :: Later a -> IO (Maybe a)
resultSoFar = \case
  -- (being worked out, its variable's empty)
  Here v _ -> join <$> tryReadMVar v
  Behind v _ -> readMVar v >>= \case
    NotStarted -> pure Nothing
    Started _ done _ -> tryReadMVar done <&> \case
      Just (Right r) -> Just r
      _ -> Nothing

-- | Do something when it's done, if it's going on (at once, if it's not).
whenDone :: Later a -> IO () -> IO ()
whenDone l act = case l of
  Here _ _ -> act
  Behind v _ -> join $ modifyMVar v $ \case
    Started since done (Just acts) -> pure (Started since done (Just (act : acts)), pure ())
    other -> pure (other, act)

-- | Start it, if nobody has: when it was, and what it's put in when it's
-- done.
start :: MVar (Progress a) -> IO a -> IO (Double, MVar (Either SomeException a))
start v act = mask_ $ modifyMVar v $ \case
  p@(Started since done _) -> pure (p, (since, done))
  NotStarted -> do
    since <- getMonotonicTime
    done <- newEmptyMVar
    void $ forkIOWithUnmask $ \unmask -> do
      r <- try (unmask act)
      putMVar done r
      acts <- modifyMVar v $ \case
        Started _ _ (Just as) -> pure (Started since done Nothing, as)
        p -> pure (p, [])
      forM_ (reverse acts) $ \a -> try (unmask a) >>= \(_ :: Either SomeException ()) -> pure ()
    pure (Started since done (Just []), (since, done))
