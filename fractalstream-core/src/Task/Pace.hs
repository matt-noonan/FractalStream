{- |
Module      : Task.Pace
Description : When a render makes way for the next, and how far ahead of
              the GPU to send it work (for both apps)
-}
module Task.Pace
  ( -- * When a render's replaced
    RenderCause(..)
  , RenderProgress(..)
  , Patience(..)
  , mayReplace
    -- * How fast a backend draws
  , Pace
  , newPace
  , readPace
  , notePace
  , pieceFactor
  , pieceTime
  , calmPieceTime
  , calmAfter
  , slowToCover
  , samplesAhead
    -- * A limit on work in progress
  , Gate
  , newGate
  , throughGate
  ) where

import FractalStream.Prelude

import Control.Concurrent.MVar
import Control.Exception (bracket_)
import Data.List (find)

-- | Why a new render's wanted. (When one's wanted for both, the
-- parameters count: the picture so far is of the old ones.)
data RenderCause = NewView | NewParameters
  deriving (Eq, Ord, Show)

-- | How far the render going on has got: whether it's done, whether every
-- part of it shows something, and how long ago it started (in seconds).
data RenderProgress = RenderProgress
  { rpFinished :: Bool
  , rpCovered :: Bool
  , rpElapsed :: Double
  }

-- | How long (in seconds) a render has, once it shows something
-- everywhere, before another may replace it: for a new view, and for new
-- parameters.
data Patience = Patience { forView :: Double, forParameters :: Double }

-- | Whether a new render may replace the one going on, or should wait, so
-- that each gets to show something however fast they're asked for (by a
-- drag, say): once it shows something everywhere, and it's had its time
-- ('Patience'); or after three tenths of a second, for a new view (which the
-- old picture, moved, can stand in for), or half of one.
mayReplace :: Patience -> RenderCause -> RenderProgress -> Bool
mayReplace Patience{..} cause RenderProgress{..} = rpFinished || case cause of
  NewView -> (rpCovered && rpElapsed >= forView) || rpElapsed >= 0.3
  NewParameters -> (rpCovered && rpElapsed >= forParameters) || rpElapsed >= 0.5

-- | How long a backend takes to draw a sample of a viewer, going by its
-- last renders (in seconds; nothing, before the first). How fast a GPU is
-- at it varies a thousandfold from one script to another.
newtype Pace = Pace (MVar (Maybe Double))

newPace :: IO Pace
newPace = Pace <$> newMVar Nothing

readPace :: Pace -> IO (Maybe Double)
readPace (Pace v) = readMVar v

-- | A render drew this many samples in this long.
notePace :: Pace -> Int -> Double -> IO ()
notePace (Pace v) samples seconds = when (samples > 0 && seconds > 0) $ modifyMVar_ v $ \before ->
  let now = seconds / fromIntegral samples
  in pure (Just (maybe now (\b -> (b + now) / 2) before))

-- | How big to make the pieces of a render, each way, as a multiple of the
-- usual size: 4, or less if a piece (of that many samples a pixel) would
-- take longer than this ('pieceTime'), since a piece that's begun can't be
-- stopped. (Bigger pieces are fewer, and each costs a trip to the GPU.)
pieceFactor :: Double -> Maybe Double -> Int -> Int -> Int
pieceFactor _ Nothing _ _ = 2
pieceFactor longest (Just pace) pieceSize samplesPerPixel =
  fromMaybe 1 (find (\k -> pace * fromIntegral (samplesPerPixel * (k * pieceSize) * (k * pieceSize)) <= longest) [4, 2])

-- | How many samples to have the GPU working on at once: 'aheadTime' of
-- work, so that a render that's dropped is out of the next one's way soon.
samplesAhead :: Maybe Double -> Maybe Int
samplesAhead pace = pace <&> \p -> max 1 (floor (min 1e9 (aheadTime / p)))

-- | Whether it'd take long to draw this many samples, at a pace.
slowToCover :: Int -> Double -> Bool
slowToCover samples pace = pace * fromIntegral samples > 0.2

-- | How long a piece should take, at most; and once a render's been going
-- on a while ('calmAfter') with nothing newer asked for, so that it's
-- likely to be wanted whole.
pieceTime, calmPieceTime, calmAfter, aheadTime :: Double
pieceTime = 0.05
calmPieceTime = 0.15
calmAfter = 0.3
aheadTime = 0.1

-- | Lets work through while there's little enough of it in progress.
data Gate = Gate (Maybe Int) (MVar (Int, Int)) (MVar ())

-- | A gate letting this much work be in progress (no limit: Nothing).
newGate :: Maybe Int -> IO Gate
newGate limit = Gate limit <$> newMVar (0, 0) <*> newEmptyMVar

-- | Do some work of this size, once there's room for it. (Two pieces are
-- always let through, whatever their size, so that the next is ready when
-- one's done.)
throughGate :: Gate -> Int -> IO a -> IO a
throughGate (Gate Nothing _ _) _ act = act
throughGate (Gate (Just limit) inside ready) size act = bracket_ enter leave act
  where
    enter = do
      entered <- modifyMVar inside $ \(n, total) -> pure $
        if n < 2 || total + size <= limit then ((n + 1, total + size), True) else ((n, total), False)
      if entered then wakeNext else takeMVar ready >> enter
    leave = modifyMVar_ inside (\(n, total) -> pure (n - 1, total - size)) >> wakeNext
    -- (one waiting tries again; if it gets in, it wakes another)
    wakeNext = void (tryPutMVar ready ())
