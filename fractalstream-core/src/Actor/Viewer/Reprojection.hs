{- |
Module      : Actor.Viewer.Reprojection
Description : Moving a picture of one view to another, until that's drawn

While a globe's turned, or the hyperbolic plane's moved, the last picture
drawn stands in for the new view's: moved to where its points are there.
Here's where each point of the new view's screen plane was on the old
one's; each app moves the picture its own way (the desktop pixel by pixel,
"UI.ProjectViewer"; the web on the page, in WebGL: @web/src/warp.ts@, which
does as 'reprojectPoint' does with 'reprojectionEntries').
-}
module Actor.Viewer.Reprojection
  ( Reprojection(..)
  , Place(..)
  , reprojection
  , reprojectPoint
  , reprojectionEntries
  , Qualities(..)
  , qualitiesOf
  , movedQualities
  , betterOf
  , goodOver
  , globeSampleRadius
  , coarseQuality
  , worthKeeping
    -- * Which pictures there are to move
  , Pictures
  , noPictures
  , pictureBegun
  , pictureDone
  , mapPictures
  , pictureViews
  , pictureDoneView
  ) where

import Actor.Viewer.Disk
import Actor.Viewer.Sphere (Globe, composeGlobe, inverseGlobe, globeEntries, applyGlobeReprojection)
import Actor.Viewer.ViewModel
import Data.Complex
import qualified Data.Vector.Unboxed as V

-- | A map from a new view's screen plane to an old one's (of a viewer
-- that showed the same kind of thing in both).
data Reprojection
  = OnThePlane
    -- ^ the screen plane's the model, in both
  | OnTheGlobe Globe
    -- ^ the globes' views composed: a point of the new globe, to the old
  | InTheHyperbolicPlane HyperbolicDisplay Mobius
    -- ^ a point of the display, in the new view, to the old
  deriving (Eq, Show)

-- | Where a point of the new view's screen plane was in the old view.
data Place
  = At !Double !Double !Double
    -- ^ there, on the old screen plane; and how much smaller things were
    --   there (less than 1) or larger, where they were smallest
  | Nearest !Double !Double -- ^ shown, but too near the globe's rim to take
                            --   it from: the nearest place that isn't, which
                            --   can stand in for it, until it's drawn, as
                            --   it's still near the rim (so it's a few
                            --   pixels away)
  | NotShown                -- ^ not shown, or too foreshortened (it'd be a
                            --   streak): there's nothing to say about it
  | OffTheModel             -- ^ it shows nothing (off the globe, say)
  deriving (Eq, Show)

-- | The pictures a viewer may be showing, by their renders' numbers, each
-- with its view: the last one done (if any has been), and the latest few
-- begun since (of which any part of one may show, over it).
data Pictures a = Pictures (Maybe (Int, a)) [(Int, a)]
  deriving (Eq, Show)

noPictures :: Pictures a
noPictures = Pictures Nothing []

-- | A render's begun. (While a view's dragged, they can be dropped one
-- after another, for as long as it is: the last one done stays.)
pictureBegun :: Int -> a -> Pictures a -> Pictures a
pictureBegun i a (Pictures done begun) = Pictures done (take 12 ((i, a) : begun))

-- | A render's done: it's the picture from now on, under any begun since.
pictureDone :: Int -> Pictures a -> Pictures a
pictureDone i ps@(Pictures done begun) = case lookup i begun of
  Just a -> Pictures (Just (i, a)) (filter ((> i) . fst) begun)
  Nothing -> if fmap fst done == Just i then ps else Pictures Nothing (filter ((> i) . fst) begun)

mapPictures :: (a -> a) -> Pictures a -> Pictures a
mapPictures f (Pictures done begun) = Pictures (fmap (fmap f) done) (map (fmap f) begun)

-- | The last one done's view.
pictureDoneView :: Pictures a -> Maybe a
pictureDoneView (Pictures done _) = fmap snd done

pictureViews :: Pictures a -> [(Int, a)]
pictureViews (Pictures done begun) = begun ++ maybe [] pure done

-- | From an old view (first) to a new one; none if they don't show the
-- same kind of thing.
reprojection :: Model -> Model -> Maybe Reprojection
reprojection old new = case (modelShape old, modelShape new) of
  (FlatShape, FlatShape) -> Just OnThePlane
  (GlobeShape o, GlobeShape n) -> Just (OnTheGlobe (inverseGlobe o `composeGlobe` n))
  (HyperbolicShape m d o, HyperbolicShape m' d' n) | m == m', d == d' ->
    Just (InTheHyperbolicPlane d (composeMobius (inverseMobius (viewMobius m d o)) (viewMobius m d n)))
  _ -> Nothing

-- | The old picture's rim is blended into the background, so nothing's
-- taken from nearer it than this (a few pixels inside it, for a globe
-- filling a window).
globeSampleRadius :: Double
globeSampleRadius = 0.985

-- | How much a globe's picture may be stretched, by being turned from near
-- its rim to the front; and how near the rim a place is for one there to
-- stand in for it ('Nearest').
mostStretched, standInRadius :: Double
mostStretched = 3
standInRadius = 0.96

reprojectPoint :: Reprojection -> Double -> Double -> Place
reprojectPoint = \case
  OnThePlane -> \x y -> At x y 1
  OnTheGlobe g ->
    let f = applyGlobeReprojection g globeSampleRadius
    in \x y ->
      let r2 = x * x + y * y
          height2 u v = max 0 (1 - u * u - v * v)
      in if r2 > 1 then OffTheModel else case f x y of
        (ox, oy, True, scale)
          | height2 ox oy * mostStretched * mostStretched >= height2 x y -> At ox oy scale
          | otherwise -> NotShown
        (ox, oy, False, none)
          | none >= 0, r2 >= standInRadius * standInRadius -> Nearest ox oy
          | otherwise -> NotShown
  InTheHyperbolicPlane display m@(Mobius _ _ c d) -> \x y ->
    if not (onDisplay display (x, y)) then OffTheModel
    else let u :+ v = applyMobius m (x :+ y)
             e :+ f = c * (x :+ y) + d
         in At u v (1 / (e * e + f * f))
{-# INLINE reprojectPoint #-}

-- | A picture's quality, where it's a coarse pass's (1, at full resolution:
-- and less, the more it's magnified).
coarseQuality :: Double
coarseQuality = 0.25

-- | Whether a picture of a quality, taken from there (at a scale: see
-- 'Place'), is about as good as a coarse pass, or better.
worthKeeping :: Double -> Bool
worthKeeping q = q * 1.5 >= coarseQuality

-- | How good a picture is at each place of its window: at the points of a
-- grid, 'gridStep' pixels apart (both edges included).
data Qualities = Qualities
  { qView :: Model
  , qSize :: (Int, Int)
  , qGrid :: V.Vector Double
  }

gridStep :: Int
gridStep = 32

gridSize :: (Int, Int) -> (Int, Int)
gridSize (w, h) = ((w + gridStep - 1) `div` gridStep + 1, (h + gridStep - 1) `div` gridStep + 1)

-- | A picture of a view, in a window this size, as good as this at each
-- pixel.
qualitiesOf :: Model -> (Int, Int) -> (Int -> Int -> Double) -> Qualities
qualitiesOf model size@(w, h) q = Qualities model size $
  V.fromList [ q (min w (c * gridStep)) (min h (r * gridStep)) | r <- [0 .. rows - 1], c <- [0 .. columns - 1] ]
  where (columns, rows) = gridSize size

-- | The same, of the best of several pictures of any views, moved to this
-- one: how good it is there, or 0 where none's worth keeping; and 1 where
-- there's nothing to show.
movedQualities :: [Qualities] -> Model -> (Int, Int) -> Qualities
movedQualities olds model size@(w, h) = qualitiesOf model size (\i j -> maximum (0 : [ f i j | f <- moved ]))
  where
    (cx, cy) = modelCenter model
    (px, py) = modelPixelDim model
    moved = [ at old r | old <- olds, Just r <- [reprojection (qView old) model] ]
    at old r = \i j ->
      let x = cx + (fromIntegral i - fromIntegral w / 2) * px
          y = cy - (fromIntegral j - fromIntegral h / 2) * py
          (ocx, ocy) = modelCenter (qView old)
          (opx, opy) = modelPixelDim (qView old)
          (ow, oh) = qSize old
      in case reprojectPoint r x y of
        OffTheModel -> 1
        At u v scale ->
          let q = scale * px / opx * qualityAt old ((u - ocx) / opx + fromIntegral ow / 2)
                                                    ((ocy - v) / opy + fromIntegral oh / 2)
          in if worthKeeping q then min 1 q else 0
        _ -> 0

-- | The quality at a pixel: the least of the grid's points around it (none,
-- outside its window).
qualityAt :: Qualities -> Double -> Double -> Double
qualityAt Qualities{..} x y
  | not (x >= 0 && y >= 0 && x <= fromIntegral (fst qSize) && y <= fromIntegral (snd qSize)) = 0
  | otherwise = minimum [ qGrid V.! (r * columns + c) | r <- [r0, min (rows - 1) (r0 + 1)], c <- [c0, min (columns - 1) (c0 + 1)] ]
  where
    (columns, rows) = gridSize qSize
    (c0, r0) = (floor x `div` gridStep, floor y `div` gridStep)

-- | The better of two pictures of one view, everywhere.
betterOf :: Qualities -> Qualities -> Qualities
betterOf a b = a { qGrid = V.zipWith max (qGrid a) (qGrid b) }

-- | Whether a picture's worth keeping all over a rectangle (its first pixel,
-- and its width and height).
goodOver :: Qualities -> (Int, Int) -> (Int, Int) -> Bool
goodOver Qualities{..} (x, y) (w, h) =
  and [ qGrid V.! (r * columns + c) > 0 | r <- range y h (rows - 1), c <- range x w (columns - 1) ]
  where
    (columns, rows) = gridSize qSize
    range a n most = [a `div` gridStep .. min most ((a + n + gridStep - 1) `div` gridStep)]

-- | The map's matrix (a Möbius map's entries: real and imaginary parts of
-- @a@, @b@, @c@, @d@), for the web's page; none on the plane.
reprojectionEntries :: Reprojection -> [Double]
reprojectionEntries = \case
  OnThePlane -> []
  OnTheGlobe g -> globeEntries g
  InTheHyperbolicPlane _ m -> mobiusEntries m
