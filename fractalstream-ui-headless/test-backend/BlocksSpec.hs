-- | A viewer's pixels come out the same however its image is cut into
-- blocks: each pixel's point is the image's origin plus its index times
-- the step ('vaOffset'), so blocks rendered separately (as a tiled,
-- progressive render does) match a render of the whole image, to the
-- last bit.
--
-- The viewer's color is the parity of x's last bit, so a point a single
-- ulp off shows. (As a control, blocks each stepped from their own first
-- point, as the kernels used to step, don't match.)
--
-- And so a progressive render ('renderProgressively': pieces, in coarse
-- passes, then at full resolution, then smoothed) comes out, once it's
-- done, just as 'renderViewerBuffer' renders the image, to the byte.
module BlocksSpec (spec) where

import Task.Pace (newPace, notePace)
import Control.Concurrent (threadDelay)
import Test.Hspec

import Actor.Ensemble (buildEnsembleFromScript, runEnsemble)
import Actor.UI (UI(..))
import Actor.Viewer (Viewer(..), ViewerArgs(..), ViewerIssues, RenderedBuffer(..),
                     Renderer(..), BlockFunction(..), viewerRenderer,
                     renderViewerBuffer, renderProgressively, Progressive(..), ImageTarget(..),
                     renderProgressivelyInto)
import Foreign.ForeignPtr (mallocForeignPtrBytes)
import Foreign.Storable (pokeByteOff)
import Data.Word (Word8)
import Actor.Layout (Dimensions(..))
import Data.DynamicValue (getDynamic, setValue)
import Foreign.ForeignPtr (withForeignPtr)
import Backends (withBackend)
import FractalStream.Backends (BackendId(..))

import Control.Monad (forM_)
import Data.List (intercalate)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Int (Int32)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr)

project :: String
project = unlines
  [ "@viewer \"V\" over (x, y)\nsetup:\n  center: (1.0000001, 0)\n  pixel size: 0.0000000000001"
  , "t := (x - 1) * 2251799813685248.0"   -- (half x's ulps past 1: 2^51)
  , "color <- if t - floor(t) < 0.25 then black else white"
  ]

width, height :: Int32
width = 64
height = 48

-- | Render the viewer's image as these blocks (column, row, width,
-- height), each given its first pixel's point by @pointOf@ and its
-- offset by @offsetOf@: the image's pixels, as RGB rows.
renderBlocks :: Viewer -> ((Int32, Int32) -> ((Double, Double), (Int32, Int32)))
             -> [(Int32, Int32, Int32, Int32)] -> IO BS.ByteString
renderBlocks viewer place blocks = do
      fn <- cpuBlocks viewer
      image <- newIORef (BS.replicate (fromIntegral (3 * width * height)) 0)
      forM_ blocks $ \(c, r, w, h) ->
        allocaBytes (fromIntegral (3 * w * h)) $ \buf -> do
          let (point, offset) = place (c, r)
          _ <- fn ViewerArgs { vaPoint = point, vaOffset = offset, vaStep = (step, step)
                             , vaPixel = (step, step), vaWidth = w, vaHeight = h
                             , vaSubsamples = 1, vaBuffer = buf }
          block <- BS.packCStringLen (castPtr buf, fromIntegral (3 * w * h))
          forM_ [0 .. h - 1] $ \j -> modifyIORef' image $ \img ->
            let at = fromIntegral (3 * ((r + j) * width + c))
                line = BS.take (fromIntegral (3 * w)) (BS.drop (fromIntegral (3 * w * j)) block)
            in BS.take at img <> line <> BS.drop (at + fromIntegral (3 * w)) img
      readIORef image
  where step = 1e-13

-- | The viewer's CPU backend's block function (which never declines),
-- its values bound. (Not the first in its order: on the web, that's the
-- GPU's, which declines without WebGPU, as under Node.)
cpuBlocks :: Viewer -> IO (ViewerArgs -> IO ViewerIssues)
cpuBlocks viewer = viewerRenderer viewer >>= either fail pure >>= \case
  Renderer tries | Just blocks <- lookup Cpu tries -> blocks >>= \case
    Left why -> fail (show why)
    Right bf -> pure (\args -> bfBlock bf args >>= either (fail . show) pure)
  Renderer _ -> fail "no CPU backend"

origin :: (Double, Double)
origin = (1.0000001 - fromIntegral width / 2 * 1e-13, fromIntegral height / 2 * 1e-13)

withViewer :: (Viewer -> IO a) -> IO a
withViewer = withViewerOf project

withViewerOf :: String -> (Viewer -> IO a) -> IO a
withViewerOf script k = do
  ens <- buildEnsembleFromScript script >>= either (fail . snd) pure
  ref <- newIORef Nothing
  let ui = UI { newEnsemble = pure ()
              , makeLayout = \_ _ _ -> pure (pure ())
              , makeViewer = \_ _ _ _ _ v -> writeIORef ref (Just v) >> pure (pure ()) }
  withBackend $ \backend -> do
    runEnsemble backend ui ens
    readIORef ref >>= maybe (fail "no viewer") k

spec :: Spec
spec = describe "a viewer's image, cut into blocks" $ do
  -- (uneven blocks: the image cut at column 37 and row 23)
  let blocks = [ (0, 0, 37, 23), (37, 0, width - 37, 23)
               , (0, 23, 37, height - 23), (37, 23, width - 37, height - 23) ]
      fromOrigin _ = (origin, (0, 0))
      ownOffset (c, r) = (origin, (c, r))
      -- (the old way: each block from its own first point)
      ownPoint (c, r) = ((fst origin + fromIntegral c * 1e-13, snd origin - fromIntegral r * 1e-13), (0, 0))

  it "is the same, to the last bit, as rendered whole" $ withViewer $ \v -> do
    whole <- renderBlocks v fromOrigin [(0, 0, width, height)]
    tiled <- renderBlocks v ownOffset blocks
    BS.length (BS.filter (== 0) whole) `shouldSatisfy` (\n -> n > 0 && n < BS.length whole)
    tiled `shouldBe` whole

  it "(and the script would show a block stepped from its own first point)" $ withViewer $ \v -> do
    whole <- renderBlocks v fromOrigin [(0, 0, width, height)]
    stepped <- renderBlocks v ownPoint blocks
    stepped `shouldNotBe` whole

  describe "rendered progressively" $ do
    forM_ [False, True] $ \smooth -> forM_ [(64, "nothing"), (24, "nothing"), (24, "some pieces")] $ \(size, shown) ->
      it ("is, once done, the image " ++ (if smooth then "smoothed" else "unsmoothed")
          ++ ", in pieces of " ++ show size ++ ", with " ++ shown ++ " shown already") $
        forM_ [project, mandelbrot] $ \script -> withViewerOf script $ \v -> do
          -- (an odd size: pieces at the edges smaller, and some too small
          -- for the coarsest passes)
          setValue (vSize v) (Dimensions (150, 101))
          expected <- renderViewerBuffer smooth v >>= either fail pure >>= bytes
          drawn <- newIORef (0 :: Int)
          got <- renderProgressively Progressive
            { prPieceSize = size, prConcurrency = 3, prPaced = False, prScale = 1, prSmooth = smooth
            , prShown = \c r -> shown /= "nothing" && even (c + r)
            , prStale = pure False, prStarted = \_ -> pure (), prCovered = pure ()
            , prDrawn = \_ -> modifyIORef' drawn (+ 1), prBackend = \_ -> pure () } v
          image <- either fail (maybe (fail "abandoned") pure) got
          bytes image >>= sameImage 150 size expected
          readIORef drawn >>= (`shouldSatisfy` (> 0))

    -- (a backend that says how fast it is, as the GPU's do: here, the
    -- platform's CPU backend, in disguise)
    forM_ [(Nothing, "not timed yet"), (Just 1e-9, "fast"), (Just 1e-3, "slow")] $ \(pace, how) ->
      forM_ [(smooth, paced, density) | smooth <- [False, True], paced <- [False, True], density <- [1, 2]] $ \(smooth, paced, density) ->
        it ("is too, with a backend that keeps its pace (" ++ how ++ "), " ++ (if paced then "paced, " else "")
            ++ (if smooth then "smoothed, " else "") ++ "at density " ++ show density) $ withViewerOf mandelbrot $ \v -> do
          setValue (vSize v) (Dimensions (150, 101))
          expected <- renderViewerBuffer smooth v >>= either fail pure >>= bytes
          p <- newPace
          forM_ pace $ \s -> notePace p 1000000 (s * 1000000)
          out <- mallocForeignPtrBytes (3 * 150 * 101)
          Renderer tries <- viewerRenderer v >>= either fail pure
          let gpu = Renderer [ (b, fmap (\bf -> bf { bfCoarse = False, bfPace = Just p }) <$> getBlocks) | (b, getBlocks) <- tries ]
          center <- getDynamic (vCenter v)
          px <- getDynamic (vPixelSize v)
          coverings <- newIORef (0 :: Int)
          drawn <- newIORef (0 :: Int)
          atCover <- newIORef (0 :: Int)
          let run shown = do
                writeIORef coverings 0 >> writeIORef drawn 0
                renderProgressivelyInto Progressive
                  { prPieceSize = 16, prConcurrency = 3, prPaced = paced, prScale = density, prSmooth = smooth
                  , prShown = shown, prStale = pure False, prStarted = \_ -> pure ()
                  , prCovered = modifyIORef' coverings (+ 1) >> readIORef drawn >>= writeIORef atCover
                  , prDrawn = \_ -> modifyIORef' drawn (+ 1), prBackend = \_ -> pure () }
                  ImageTarget { itWidth = 150, itHeight = 101, itCenter = center, itPixelSize = px, itAspect = 1
                              , itWith = withForeignPtr out, itFinals = Nothing } gpu
              whole = withForeignPtr out (\q -> BS.packCStringLen (castPtr q, 3 * 150 * 101))
          forM_ [\_ _ -> False, \c r -> even (c + r), \_ _ -> True] $ \shown -> do
            _ <- run shown
            whole >>= sameImage 150 16 expected
            readIORef coverings >>= (`shouldBe` 1)

    forM_ [False, True] $ \smooth ->
      it ("gathers what's left into bigger pieces, once it's been going a while" ++ (if smooth then " (smoothed)" else "")) $
        withViewerOf mandelbrot $ \v -> do
          setValue (vSize v) (Dimensions (150, 101))
          expected <- renderViewerBuffer smooth v >>= either fail pure >>= bytes
          p <- newPace
          -- (so that a piece is 16 pixels, or 32 once it's gathered)
          notePace p 1000000 (if smooth then 25 else 100)
          sizes <- newIORef []
          center <- getDynamic (vCenter v)
          px <- getDynamic (vPixelSize v)
          out <- mallocForeignPtrBytes (3 * 150 * 101)
          Renderer tries <- viewerRenderer v >>= either fail pure
          let slowed bf = bf { bfCoarse = False, bfPace = Just p, bfBlock = \args -> do
                atomicModifyIORef' sizes (\xs -> (fromIntegral (vaWidth args) : xs, ()))
                threadDelay 15000
                bfBlock bf args }
          _ <- renderProgressivelyInto Progressive
            { prPieceSize = 16, prConcurrency = 3, prPaced = True, prScale = 1, prSmooth = smooth
            , prShown = \_ _ -> False, prStale = pure False, prStarted = \_ -> pure ()
            , prCovered = pure (), prDrawn = \_ -> pure (), prBackend = \_ -> pure () }
            ImageTarget { itWidth = 150, itHeight = 101, itCenter = center, itPixelSize = px, itAspect = 1
                        , itWith = withForeignPtr out, itFinals = Nothing }
            (Renderer [ (b, fmap slowed <$> getBlocks) | (b, getBlocks) <- tries ])
          withForeignPtr out (\q -> BS.packCStringLen (castPtr q, 3 * 150 * 101)) >>= sameImage 150 16 expected
          seen <- readIORef sizes
          let unit = if smooth then 2 else 1 :: Int
          seen `shouldSatisfy` elem (16 * unit)
          seen `shouldSatisfy` elem (32 * unit)

    it "draws a slow backend's coarse pass first, only where nothing's shown" $ withViewerOf mandelbrot $ \v -> do
      setValue (vSize v) (Dimensions (96, 64))
      p <- newPace
      notePace p 1000 1
      out <- mallocForeignPtrBytes (3 * 96 * 64)
      withForeignPtr out $ \q -> forM_ [0 .. 3 * 96 * 64 - 1] $ \i -> pokeByteOff q i (7 :: Word8)
      Renderer tries <- viewerRenderer v >>= either fail pure
      covered <- newIORef False
      _ <- renderProgressivelyInto Progressive
        { prPieceSize = 16, prConcurrency = 1, prPaced = True, prScale = 1, prSmooth = False
        , prShown = \c _ -> c < 3, prStale = readIORef covered, prStarted = \_ -> pure ()
        , prCovered = writeIORef covered True, prDrawn = \_ -> pure (), prBackend = \_ -> pure () }
        ImageTarget { itWidth = 96, itHeight = 64, itCenter = (-0.75, 0), itPixelSize = 0.03, itAspect = 1
                    , itWith = withForeignPtr out, itFinals = Nothing }
        (Renderer [ (b, fmap (\bf -> bf { bfCoarse = False, bfPace = Just p }) <$> getBlocks) | (b, getBlocks) <- tries ])
      readIORef covered >>= (`shouldBe` True)
      pixels <- withForeignPtr out $ \q -> BS.packCStringLen (castPtr q, 3 * 96 * 64)
      let at x y = BS.index pixels (3 * (y * 96 + x))
      [ at x y | y <- [0 .. 63], x <- [0 .. 47] ] `shouldSatisfy` all (== 7)
      [ at x y | y <- [0 .. 63], x <- [48 .. 95] ] `shouldSatisfy` notElem 7
      -- (squares of 4)
      [ at x y == at (4 * (x `div` 4)) (4 * (y `div` 4)) | y <- [0 .. 63], x <- [48 .. 95] ] `shouldSatisfy` and

    it "leaves a target's final pixels alone in the coarse passes" $ withViewerOf mandelbrot $ \v -> do
      -- (a target whose left half is final, filled with a color the
      -- viewer never draws; the render stopped once its first, coarse,
      -- passes are done)
      let (w, h) = (96, 64)
      out <- mallocForeignPtrBytes (3 * w * h)
      finals <- mallocForeignPtrBytes (w * h)
      withForeignPtr out $ \p -> forM_ [0 .. w * h - 1] $ \i -> forM_ [0, 1, 2] $ \c ->
        pokeByteOff p (3 * i + c) (7 :: Word8)
      withForeignPtr finals $ \p -> forM_ [0 .. w * h - 1] $ \i ->
        pokeByteOff p i (if i `mod` w < w `div` 2 then 1 else 0 :: Word8)
      covered <- newIORef False
      renderer <- viewerRenderer v >>= either fail pure
      _ <- renderProgressivelyInto Progressive
        { prPieceSize = 16, prConcurrency = 1, prPaced = False, prScale = 1, prSmooth = False, prShown = \_ _ -> False
        , prStale = readIORef covered, prStarted = \_ -> pure (), prCovered = writeIORef covered True
        , prDrawn = \_ -> pure (), prBackend = \_ -> pure () }
        ImageTarget { itWidth = w, itHeight = h, itCenter = (-0.75, 0), itPixelSize = 0.03, itAspect = 1
                    , itWith = withForeignPtr out, itFinals = Just finals } renderer
      readIORef covered >>= (`shouldBe` True)
      pixels <- withForeignPtr out $ \p -> BS.packCStringLen (castPtr p, 3 * w * h)
      let at x y = BS.index pixels (3 * (y * w + x))
      [ at x y | y <- [0 .. h - 1], x <- [0 .. w `div` 2 - 1] ] `shouldSatisfy` all (== 7)
      [ at x y | y <- [0 .. h - 1], x <- [w `div` 2 .. w - 1] ] `shouldSatisfy` any (/= 7)

    it "stops, once it's stale" $ withViewerOf mandelbrot $ \v -> do
      drawn <- newIORef (0 :: Int)
      got <- renderProgressively Progressive
        { prPieceSize = 16, prConcurrency = 1, prPaced = False, prScale = 1, prSmooth = False, prShown = \_ _ -> False
        , prStale = (> 3) <$> readIORef drawn, prStarted = \_ -> pure (), prCovered = pure ()
        , prDrawn = \_ -> modifyIORef' drawn (+ 1), prBackend = \_ -> pure () } v
      either fail (maybe (pure ()) (const (expectationFailure "it wasn't abandoned"))) got
      readIORef drawn >>= (`shouldBe` 4)
  where
    bytes RenderedBuffer{..} = withForeignPtr rbPixels $ \p ->
      BS.packCStringLen (castPtr p, 3 * rbWidth * rbHeight)

-- | Two images (RGB rows, this wide) the same; or a failure saying how many
-- pixels differ, and where (and in which piece, of this size) the first
-- few are. (Not their bytes: hspec's diff of two images' worth of them
-- took half an hour on CI.)
sameImage :: Int -> Int -> BS.ByteString -> BS.ByteString -> Expectation
sameImage w piece expected got
  | got == expected = pure ()
  | BS.length got /= BS.length expected =
      expectationFailure ("sizes differ: " ++ show (BS.length got) ++ " bytes, not " ++ show (BS.length expected))
  | otherwise =
      let px b i = BS.unpack (BS.take 3 (BS.drop (3 * i) b))
          diffs = [ i | i <- [0 .. BS.length got `div` 3 - 1], px got i /= px expected i ]
          describeAt i = let (y, x) = i `divMod` w
                         in "(" ++ show x ++ ", " ++ show y ++ ") in piece (" ++ show (x `div` piece) ++ ", "
                            ++ show (y `div` piece) ++ "): " ++ show (px got i) ++ ", not " ++ show (px expected i)
      in expectationFailure (show (length diffs) ++ " of " ++ show (BS.length got `div` 3) ++ " pixels differ; "
                             ++ intercalate "; " (map describeAt (take 8 diffs)))

mandelbrot :: String
mandelbrot = unlines
  [ "@viewer \"M\" over C\nsetup:\n  center: -0.75\n  pixel size: 1/50"
  , "z := 0", "k := 0"
  , "while |z| < 10 and k < 100:", "  z <- z^2 + C", "  k <- k + 1"
  , "color <- rgb(k / 100, 0.5, 1 - k / 100)" ]
