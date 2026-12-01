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

  it "isn't done between different kinds of view" $ do
    reprojection (view FlatShape) (view (GlobeShape noGlobe)) `shouldBe` Nothing
    reprojection (view (HyperbolicShape DiskModel DiskDisplay identityIsometry))
                 (view (HyperbolicShape DiskModel HalfPlaneDisplay identityIsometry)) `shouldBe` Nothing
