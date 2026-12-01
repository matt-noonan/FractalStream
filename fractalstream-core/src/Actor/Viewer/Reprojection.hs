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
  , globeSampleRadius
    -- * Which pictures there are to move
  , Pictures
  , noPictures
  , pictureBegun
  , pictureDone
  , mapPictures
  , pictureViews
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
  = At !Double !Double      -- ^ there, on the old screen plane
  | Nearest !Double !Double -- ^ not shown: the nearest place that was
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
pictureBegun i a (Pictures done begun) = Pictures done (take 4 ((i, a) : begun))

-- | A render's done: it's the picture from now on, under any begun since.
pictureDone :: Int -> Pictures a -> Pictures a
pictureDone i ps@(Pictures done begun) = case lookup i begun of
  Just a -> Pictures (Just (i, a)) (filter ((> i) . fst) begun)
  Nothing -> if fmap fst done == Just i then ps else Pictures Nothing (filter ((> i) . fst) begun)

mapPictures :: (a -> a) -> Pictures a -> Pictures a
mapPictures f (Pictures done begun) = Pictures (fmap (fmap f) done) (map (fmap f) begun)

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
  OnThePlane -> At
  OnTheGlobe g ->
    let f = applyGlobeReprojection g globeSampleRadius
    in \x y -> if x * x + y * y > 1 then OffTheModel else case f x y of
      (ox, oy, True) -> At ox oy
      (ox, oy, False) -> Nearest ox oy
  InTheHyperbolicPlane display m -> \x y ->
    if not (onDisplay display (x, y)) then OffTheModel
    else let u :+ v = applyMobius m (x :+ y) in At u v
{-# INLINE reprojectPoint #-}

-- | The map's matrix (a Möbius map's entries: real and imaginary parts of
-- @a@, @b@, @c@, @d@), for the web's page; none on the plane.
reprojectionEntries :: Reprojection -> [Double]
reprojectionEntries = \case
  OnThePlane -> []
  OnTheGlobe g -> globeEntries g
  InTheHyperbolicPlane _ m -> mobiusEntries m
