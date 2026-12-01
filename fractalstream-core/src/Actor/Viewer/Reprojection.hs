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
  , shownIn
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
  | Nearest !Double !Double -- ^ not shown (or too near the globe's rim to
                            --   take it from): the nearest place that was
                            --   (until it's drawn, its color's a stand-in)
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

reprojectPoint :: Reprojection -> Double -> Double -> Place
reprojectPoint = \case
  OnThePlane -> \x y -> At x y 1
  OnTheGlobe g ->
    let f = applyGlobeReprojection g globeSampleRadius
    in \x y -> if x * x + y * y > 1 then OffTheModel else case f x y of
      (ox, oy, True, scale) -> At ox oy scale
      (ox, oy, False, _) -> Nearest ox oy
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

-- | Whether an old view's picture, of a quality, in a window this size,
-- showed a new view's screen point well enough to take it from there (or
-- there's nothing to show); given whether it has anything at a pixel.
shownIn :: (Int, Int) -> Double -> (Double -> Double -> Bool) -> Model -> Model -> Reprojection -> (Double, Double) -> Bool
shownIn (w, h) quality hasAt old new r (x, y) = case reprojectPoint r x y of
  OffTheModel -> True
  Nearest _ _ -> False
  At u v scale ->
    let (cx, cy) = modelCenter old
        (px, py) = modelPixelDim old
    in worthKeeping (quality * scale * fst (modelPixelDim new) / px) && abs (u - cx) <= fromIntegral w / 2 * px && abs (v - cy) <= fromIntegral h / 2 * py
         && hasAt ((u - cx) / px + fromIntegral w / 2) ((cy - v) / py + fromIntegral h / 2)

-- | The map's matrix (a Möbius map's entries: real and imaginary parts of
-- @a@, @b@, @c@, @d@), for the web's page; none on the plane.
reprojectionEntries :: Reprojection -> [Double]
reprojectionEntries = \case
  OnThePlane -> []
  OnTheGlobe g -> globeEntries g
  InTheHyperbolicPlane _ m -> mobiusEntries m
