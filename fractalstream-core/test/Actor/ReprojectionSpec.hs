-- | Moving a picture from one view to another.
module Actor.ReprojectionSpec (spec) where

import Actor.Viewer.Disk
import Actor.Viewer.Reprojection
import Actor.Viewer.Sphere
import Actor.Viewer.ViewModel
import Control.Monad (forM_)
import Test.Hspec

close2 :: (Double, Double) -> (Double, Double) -> Bool
close2 (a, b) (c, d) = abs (a - c) < 1e-9 && abs (b - d) < 1e-9

spec :: Spec
spec = describe "moving a picture" $ do
  let view = Model (0, 0) (0.01, 0.01)
      points = [(0, 0), (0.3, -0.2), (-0.5, 0.6), (0.1, 0.9)]

  it "on the globe, takes a point to where the same point of the sphere was" $ do
    let (g1, g2) = (globeFacing (0.3, -1), trackballGlobe (globeFacing (0.3, -1)) (0, 0) (0.2, 0.1))
    r <- maybe (fail "no map") pure (reprojection (view (GlobeShape g1)) (view (GlobeShape g2)))
    forM_ points $ \p -> case uncurry (reprojectPoint r) p of
      At x y _ -> (screenToPlane g1 (x, y), screenToPlane g2 p) `shouldSatisfy` \case
        (Just a, Just b) -> close2 a b
        _ -> False
      Nearest x y -> sqrt (x * x + y * y) `shouldSatisfy` (\d -> abs (d - globeSampleRadius) < 1e-9)
      NotShown -> pure ()
      OffTheModel -> expectationFailure "off the globe"
    uncurry (reprojectPoint r) (0.9, 0.9) `shouldBe` OffTheModel

  forM_ [DiskModel, HalfPlaneModel] $ \model -> forM_ [DiskDisplay, HalfPlaneDisplay] $ \display ->
    it ("in the hyperbolic plane, does too (" ++ show model ++ ", " ++ show display ++ ")") $ do
      let v1 = isometryFacing (0.2, 0.4)
          v2 = dragOnDisplay display v1 (0.1, 0.3) (0.2, 0.5)
      r <- maybe (fail "no map") pure $
        reprojection (view (HyperbolicShape model display v1)) (view (HyperbolicShape model display v2))
      forM_ (filter (onDisplay display) points) $ \p -> case uncurry (reprojectPoint r) p of
        At x y _ -> (screenToModelH model display v1 (x, y), screenToModelH model display v2 p) `shouldSatisfy` \case
          (Just a, Just b) -> close2 a b
          _ -> False
        _ -> expectationFailure "not shown"
      uncurry (reprojectPoint r) (-2, -2) `shouldBe` OffTheModel

  it "keeps the last picture done, however many renders are begun after it" $ do
    let begin ps i = pictureBegun i (show i) ps
        afterDrops = foldl begin (pictureDone 2 (foldl begin noPictures [1, 2])) [3 .. 50 :: Int]
    lookup 2 (pictureViews afterDrops) `shouldBe` Just "2"
    lookup 50 (pictureViews afterDrops) `shouldBe` Just "50"
    length (pictureViews afterDrops) `shouldSatisfy` (<= 13)
    pictureViews (pictureDone 49 afterDrops) `shouldBe` [(50, "50"), (49, "49")]
    lookup 2 (pictureViews (mapPictures (++ "!") afterDrops)) `shouldBe` Just "2!"

  it "says how much smaller things were in the old view" $ do
    let turned = trackballGlobe noGlobe (0, 0) (0.8, 0)
        scaleFrom old new p = reprojection (view (GlobeShape old)) (view (GlobeShape new)) >>= \r ->
          case uncurry (reprojectPoint r) p of { At x y s -> Just (x, y, s); _ -> Nothing }
    -- (turned from near the rim to the middle: foreshortened there)
    case scaleFrom turned noGlobe (-0.8, 0) of
      Just (_, _, s) -> s `shouldSatisfy` (<= 1 + 1e-9)
      Nothing -> pure ()
    case scaleFrom noGlobe (trackballGlobe noGlobe (0.8, 0) (0, 0)) (0, 0) of
      Just (x, y, s) -> do
        x `shouldSatisfy` (\v -> abs (v - 0.8) < 1e-9)
        y `shouldSatisfy` (\v -> abs v < 1e-9)
        s `shouldSatisfy` (\v -> abs (v - 0.6) < 1e-9)
      Nothing -> expectationFailure "not shown"
    let v2 = dragOnDisplay DiskDisplay identityIsometry (0.1, 0) (0.6, 0)
    case reprojection (view (HyperbolicShape DiskModel DiskDisplay identityIsometry)) (view (HyperbolicShape DiskModel DiskDisplay v2)) of
      Just r | At x _ s <- reprojectPoint r 0.3 0, At x' _ _ <- reprojectPoint r 0.300001 0 ->
        s `shouldSatisfy` (\v -> abs (v - (x' - x) / 1e-6) < 1e-4)
      _ -> expectationFailure "no map"
    map worthKeeping [1, 0.25, 0.1] `shouldBe` [True, True, False]

  it "says nothing of what the old view's far side showed, or of streaks" $ do
    -- (turned a quarter: the front was the rim; the right half, the far side)
    let quarter = trackballGlobe (trackballGlobe noGlobe (0.7071067811865476, 0) (0, 0)) (0.7071067811865476, 0) (0, 0)
    r <- maybe (fail "no map") pure (reprojection (view (GlobeShape noGlobe)) (view (GlobeShape quarter)))
    let at x = reprojectPoint r x 0
        shownAt x = case at x of { At _ _ _ -> True; _ -> False }
    -- (its left half was the old right half)
    map shownAt [-0.9, -0.7, -0.5] `shouldBe` [True, True, True]
    -- (near the middle, it'd be stretched more than 3 times)
    map at [-0.2, 0, 0.2, 0.5, 0.9] `shouldBe` replicate 5 NotShown
    -- (barely turned: the rim's own, a few pixels away)
    let barely = trackballGlobe noGlobe (0.01, 0) (0, 0)
    r' <- maybe (fail "no map") pure (reprojection (view (GlobeShape noGlobe)) (view (GlobeShape barely)))
    case reprojectPoint r' 0 0.99 of
      Nearest _ _ -> pure ()
      other -> expectationFailure (show other)

  describe "how good a picture is" $ do
    let flat c px = Model c (px, px) FlatShape
        size = (200, 100)
        whole m = qualitiesOf m size (\_ _ -> 1)
        over q = goodOver q (0, 0) size
    it "stays, in the same view" $ over (movedQualities [whole (flat (0, 0) 0.01)] (flat (0, 0) 0.01) size) `shouldBe` True
    it "is none where a pan shows something new" $ do
      let q = movedQualities [whole (flat (0, 0) 0.01)] (flat (0.5, 0) 0.01) size
      over q `shouldBe` False
      goodOver q (0, 0) (64, 100) `shouldBe` True
    it "is less the more it's magnified" $
      [ over (movedQualities [whole (flat (0, 0) 0.01)] (flat (0, 0) (0.01 / k)) size) | k <- [1, 4, 8] ]
        `shouldBe` [True, True, False]
    it "is none of a piece that was never drawn, however often it's moved" $ do
      let hole = qualitiesOf (flat (0, 0) 0.01) size (\x _ -> if x >= 64 && x < 96 then 0 else coarseQuality)
          moves = iterate (\q -> movedQualities [q] (flat (0, 0) 0.01) size) hole
      goodOver (moves !! 5) (64, 0) (32, 100) `shouldBe` False
      goodOver (moves !! 5) (128, 0) (64, 100) `shouldBe` True
    it "loses what's turned out to the rim and back" $ do
      let g0 = noGlobe
          out = trackballGlobe g0 (0, 0) (0.99, 0)
          m g = Model (0, 0) (0.01, 0.01) (GlobeShape g)
          sz = (200, 200)
          start = qualitiesOf (m g0) sz (\_ _ -> coarseQuality)
          back = movedQualities [movedQualities [start] (m out) sz] (m g0) sz
          q = movedQualities [start] (m g0) sz
      goodOver q (70, 70) (60, 60) `shouldBe` True
      goodOver back (70, 70) (60, 60) `shouldBe` False

  it "isn't done between different kinds of view" $ do
    reprojection (view FlatShape) (view (GlobeShape noGlobe)) `shouldBe` Nothing
    reprojection (view (HyperbolicShape DiskModel DiskDisplay identityIsometry))
                 (view (HyperbolicShape DiskModel HalfPlaneDisplay identityIsometry)) `shouldBe` Nothing
