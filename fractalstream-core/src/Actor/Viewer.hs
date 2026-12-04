module Actor.Viewer
  ( ViewerContext(..)
  , buildViewerContext
  , parseViewerScript
  , InternalX
  , InternalY
  , InternalDX
  , InternalDY
  , ViewerEnv
  , InternalViewerEnv
  , MissingViewerArgs
  , SomeViewerWithContext(..)
  , hoistViewerCode
  , hoistedViewerFunction
  , ViewerCompiler(..)
  , ViewerArgs(..)
  , ViewerFunction(..)
  , ViewGeometry(..)
  , BlockFunction(..)
  , CompiledViewer(..)
  , cpuViewer
  , ViewerChain(..)
  , Renderer(..)
  , viewerRenderer
  , meanwhileRenderer
  , preparingTime
  , whenPrepared
  , viewerDeclines
  , viewerBackends
  , runRenderer
  , ViewerIssues(..)
  , describeViewerIssues
  , describeRenderIssues
  , Viewer(..)
  , refreshOverlay
  , refreshOverlayWith
  , CodeWithArgs(..)
  , cloneViewer
  , onParameterChanges
  , runViewerFunction
  , assertMissingViewerArgs
  , snapshotToFile
  , withRenderedViewerBuffer
  , RenderedBuffer(..)
  , renderViewerBuffer
  , renderViewerBufferAt
  , Progressive(..)
  , ImagePiece(..)
  , renderProgressively
  , ImageTarget(..)
  , renderProgressivelyInto
  , pointerText
  , viewProjection
  , overlayProjections
  , switchView
  , centerViewOn
  , viewReductionFor
  , reducedView
  , dragView
  , allGrey
  , defaultIterLimit
  , defaultMaxRadius
  , defaultMinRadius
  -- * Backend
  , ToolRunnerFactory(..)
  , ToolRunner(..)
  , defaultToolRunner
  , Backend(..)
  , CpuBackend(..)
  , ViewerBackends(..)
  , withBackends
  , defaultToolRunnerFactory
  ) where

import FractalStream.Prelude

import Actor.Viewer.Types
import FractalStream.Backends
import Actor.Autocolor (AutocolorLookup)
import Data.DynamicValue
import Actor.Layout (Dimensions(..), OverlayButton(..))
import Actor.Tool
import Actor.Event ( ToolRunner(..), defaultToolRunner, EventArgument_, ParsedToolScript
                   , Coordinate(..), ViewKind(..), hyperbolicDisplay, hyperbolicModel, bindOrDeclare, RealIn(..), bindFreshReals
                   , pixelWidthVar, pixelHeightVar, PixelDims, ToolDispatcher
                   , ToolExec, EventArgument(..), HandlerRun(..), newCancelFlag, CancelFlag, Event )
import Language.Code.Hoist (Split, splitHoistable, hoistedIterations, hoistedStuck)
import Language.Code.Typecheck (expandParsedCode, runParsedCodeFor, runExpandedCodeFor)
import Language.Code.InterpretIO (IORefTypeOfBinding)
import Language.Value.Typing (strictTypeEnv, surfaceTypeMarker, markSphere)
import Language.Value.Builtins ( internalIterations, internalStuck, internalIterationLimit
                               , internalEscapeRadius, internalVanishingRadius )
import Data.IORef (newIORef, readIORef, writeIORef, atomicModifyIORef')
import Control.Exception (SomeException, try)
import Data.List (isInfixOf)
import GHC.Clock (getMonotonicTime)
import qualified Data.Set as Set
import Language.Environment
import Language.Typecheck (TC(..), ppError)
import Language.Value.Parser
import Language.Code
import Language.Draw
import Language.Code.Parser
import Control.Concurrent.MVar
import Task.Concurrent (forPool_, forPoolFrom_, renderConcurrency)
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.List (groupBy)
import Task.Pace
import Task.Later
import Actor.Viewer.Reprojection (coarseQuality)
import Task.Block (progressivePlan)
import Language.Parser.SourceRange
import Language.Value.Evaluator
import Foreign
import Data.PNG
import Actor.Viewer.Sphere (sphereViewName, onTheSphere, Globe, Projection(..), ScreenView(..), globeFacingRolled, globeTurn, globeZoom, planeToScreen, trackballGlobe)
import Actor.Viewer.Group (groupMarkerName, groupFoldCode, groupVariables, FoldData, viewReduction, tileViews)
import Actor.Viewer.Lattice (Lattice, latticeShifts)
import Actor.Viewer.Disk (hyperbolicViewName, inTheHyperbolicPlane, Isometry, modelToScreenH, dragOnDisplay, displayScreen, axisAtBottom, viewShowing, HyperbolicDisplay(..))
import qualified Data.Map as Map
import Text.Printf (printf)

data ViewerContext env = ViewerContext
  { vcContext :: Context DynamicValue env
  , vcCoord   :: Coordinate
  , vcIterLimit :: Maybe (Value
      '( '(InternalEscapeRadius, RealT) ':
         '(InternalVanishingRadius, RealT) ':
         ViewerEnv env, 'IntegerT))
  , vcEscapes  :: Maybe (Value
      '( '(InternalVanishingRadius, RealT) ':
         ViewerEnv env, 'RealT))
  , vcVanishes   :: Maybe (Value
      '( ViewerEnv env, 'RealT))
  }

-- | Build a 'ViewerContext' from already-resolved (non-reactive) pieces:
-- the config context, the coordinate variable's name, and the raw
-- iteration-limit\/escape-radius\/vanishing-radius expressions (if given).
-- Extracted from 'Actor.Viewer.Complex.ComplexViewer's @code:@ codec so
-- that a caller which has already resolved these values some other way
-- (e.g. the unified-script builder, which has no 'Dynamic' dependencies
-- to wait on) can build the same 'ViewerContext' without duplicating the
-- internal-argument bookkeeping below.
buildViewerContext :: forall env
                     . EnvironmentProxy env
                    -> Context DynamicValue env
                    -> Coordinate
                    -> Maybe ParsedValue
                    -> Maybe ParsedValue
                    -> Maybe ParsedValue
                    -> Either String (ViewerContext env)
buildViewerContext env vcContext vcCoord mIterLimit mEscape mVanish =
  withEnvironment env $ do
    let assertAbsentViewerArgs :: forall e t
                                 . EnvironmentProxy e
                                -> (MissingViewerArgs e => Either String t)
                                -> Either String t
        assertAbsentViewerArgs e action =
          fromMaybe (Left "Internal error") (assertMissingViewerArgs e action)

    vcIterLimit <- case mIterLimit of
      Nothing -> Right Nothing
      Just pv -> assertAbsentViewerArgs env $
        case lookupEnv (Proxy @InternalVanishingRadius) RealType env of
          Absent pf -> recallIsAbsent pf $
            case lookupEnv (Proxy @InternalEscapeRadius) RealType env of
              Absent pf' -> recallIsAbsent pf' $ case pv `atType` IntegerType of
                TC (Left err) -> Left ("Error with internal iteration limit: " ++ ppError err)
                TC (Right x)  -> Right (Just x)
              _ -> Left "Internal error"
          _ -> Left "Internal error"

    vcEscapes <- case mEscape of
      Nothing -> Right Nothing
      Just pv -> assertAbsentViewerArgs env $
        case lookupEnv (Proxy @InternalVanishingRadius) RealType env of
          Absent pf -> recallIsAbsent pf $ case pv `atType` RealType of
            TC (Left err) -> Left ("Error with internal escape radius: " ++ ppError err)
            TC (Right x)  -> Right (Just x)
          _ -> Left "Internal error"

    vcVanishes <- case mVanish of
      Nothing -> Right Nothing
      Just pv -> assertAbsentViewerArgs env $
        case pv `atType` RealType of
          TC (Left err) -> Left ("Error with internal vanishing radius: " ++ ppError err)
          TC (Right x)  -> Right (Just x)

    Right ViewerContext{..}

data SomeViewerWithContext where
  SomeViewerWithContext :: forall env
     . MissingViewerArgs env
    => Context DynamicValue env
    -> Code (ViewerEnv env)
    -> Maybe (Code env)
       -- ^ The part of the viewer's code that's the same for every pixel,
       -- to be run once per render, before the rest (see
       -- 'hoistViewerCode' and 'hoistedViewerFunction'): its results are
       -- variables of the context, which the rest reads.
    -> SomeViewerWithContext

-- | A block of pixels for a viewer to render (see 'ViewerFunction').
data ViewerArgs = ViewerArgs
  { vaPoint      :: (Double, Double)
    -- ^ the point of the image's first pixel (its top left one), not
    --   the block's: see 'vaOffset'
  , vaOffset     :: (Int32, Int32)
    -- ^ where the block's first pixel is in the image (its column and
    --   row). A pixel's point is the image's first one, plus its column
    --   (or minus its row) times the step: from the image's origin and
    --   the pixel's index in it, not stepped to from the block's start,
    --   so a pixel's point (to the last bit) doesn't depend on how the
    --   image is cut into blocks.
  , vaStep       :: (Double, Double)
    -- ^ how far apart the block's pixels are, in the model
  , vaPixel      :: (Double, Double)
    -- ^ a pixel's width and height as the viewer's code sees them (its
    --   @pixel_size@, or @pixel_width@ and @pixel_height@): usually the
    --   step, but a pixel of the screen, as the user sees one, where the
    --   block is sampled more finely than that (a smoothed render, or a
    --   frontend drawing at a high-DPI screen's density)
  , vaWidth      :: Int32
  , vaHeight     :: Int32
  , vaSubsamples :: Int32
  , vaBuffer     :: Ptr Word8
  }

data CodeWithArgs where
  CodeWithArgs :: forall env
                . MissingViewerArgs env
               => IO (Either String (Context HaskellValue env))
               -> Maybe (Code (ViewerEnv env))
               -> ViewerChain env
               -> CodeWithArgs

data Viewer = Viewer
  { vTitle     :: Variable String
  , vSize      :: Variable Dimensions
  , vPosition  :: Variable Dimensions
  , vCanResize :: Bool
  , vCenter    :: Variable (Double, Double)
  , vPixelSize :: Variable Double
    -- ^ The width of a pixel, in model coordinates.
  , vAspect    :: Variable Double
    -- ^ The height of a pixel over its width. Always 1 for a complex
    -- viewer (see 'vCoordinate'), whose pixels are square.
  , vOriginalCenter    :: (Double, Double)
  , vOriginalPixelSize :: Double
  , vOriginalAspect    :: Double
    -- ^ The view the script's own @center=@\/@pixel size:@\/@aspect=@
    -- attributes describe (or the defaults, without them). 'vCenter',
    -- 'vPixelSize', and 'vAspect' start out here too, unless a frontend
    -- restores a saved view over them; either way, a frontend's
    -- "original view" action comes back to this one.
  , vCoordinate :: Coordinate
    -- ^ How the viewer's points are named: a complex viewer's pixels are
    -- square, while a real viewer's aspect can be changed.
  , vView :: Variable ViewKind
    -- ^ Whether a complex viewer shows the plane or the sphere. On the
    -- sphere, 'vCenter' is the globe's center on the screen (0), and
    -- 'vPixelSize' is in units of the sphere's radius.
  , vGlobe :: Variable Globe
    -- ^ The globe's orientation and zoom, on the sphere (see
    -- "Actor.Viewer.Sphere"). The globe fills the window: 'vPixelSize'
    -- follows the window's size ('globeScreenPixelSize').
  , vIsometry :: Variable Isometry
    -- ^ The view of the hyperbolic plane, in the disk (see
    -- "Actor.Viewer.Disk"): the screen point @s@ shows the model point
    -- @V(s)@. In the disk, 'vCenter' and 'vPixelSize' place the screen on
    -- the disk (in units of its radius), as on the plane.
  , vOriginalView :: ViewKind
  , vOriginalGlobe :: Globe
  , vOriginalIsometry :: Isometry
  , vOriginalHyperbolicPixelSizes :: (Double, Double)
    -- ^ The pixel sizes a hyperbolic viewer's displays start with: the
    -- disk's, and the half-plane's
  , vGroup :: Maybe (Dynamic FoldData)
    -- ^ A hyperbolic viewer's group (@modulo the group@), ready to fold with: its
    -- code sees points folded into the group's polygon (see
    -- "Actor.Viewer.Group")
  , vOriginalPlaneView :: ((Double, Double), Double)
    -- ^ The plane view the script describes (center and pixel size),
    -- whichever view it starts with.
  , vSaveView  :: IO ()
  , vListen    :: IO () -> IO (IO ())
  , vDrawCmds  :: IO [[DrawCommand]]
  , vDrawCmdsChanged :: IO Bool
  , vCodeWithArgs :: CodeWithArgs
  , vBackendOverride :: Variable (Maybe BackendId)
    -- ^ The backend this viewer tries first, ahead of the app's order
    --   ('backendPreference'), if it's been told to prefer one (from its
    --   menu): see 'effectiveOrder'.
  , vTools     :: Dynamic [Tool]
  , vTiled     :: Maybe (Variable Bool)
    -- ^ With a lattice or a group, whether it shows all of its tiles
    -- (@tiled:@, and its menu), or only its fundamental domain, the rest
    -- greyed out: its tools' drawings aren't copied into other tiles then,
    -- and its view isn't reduced (see 'viewReductionFor').
  , vOriginalTiled :: Maybe Bool
    -- ^ What its script's @tiled:@ starts 'vTiled' with.
  , vLattice   :: Maybe (Dynamic (Maybe Lattice))
    -- ^ Its lattice (`modulo the lattice`), if it has one: its tools' drawings are
    -- repeated in each tile on the screen (see 'overlayProjections').
  , vVisible   :: Dynamic Bool
    -- ^ Whether the viewer is shown (its @show if:@): a hidden one's
    -- window is hidden, and it isn't drawn (see 'vListen').
  , vSelectTool :: Maybe Tool
    -- ^ The built-in "Select ..." tool (also in 'vTools'), when the
    --   viewer's coordinate is a configuration variable (or a pair of
    --   them) that clicking can set. A frontend selects it when it first
    --   opens the viewer, instead of navigating.
  , vRefreshOverlay :: CancelFlag -> PixelDims -> IO ()
    -- ^ Run the viewer's overlay's @on refresh:@ block (if it has an
    --   overlay), for a view with the given pixel size: its drawings go
    --   to a layer below every tool's. A frontend runs it whenever the
    --   view changes, and when 'vListenOverlay' says to, and before it
    --   draws tool drawings anywhere they can't be kept up to date that
    --   way (a capture, a movie frame). Safe to call from any thread, and
    --   never throws: a failing overlay only reports its error on stderr.
    --   Setting the flag stops the run, with no effect (see 'HandlerRun');
    --   'refreshOverlay' runs it with a flag of its own.
  , vStopOverlay :: IO ()
    -- ^ Turn the overlay off: its drawings are erased, and refreshing it
    --   does nothing from then on, for this build of the viewer (a
    --   frontend does this when the user stops a slow overlay, which
    --   would otherwise only run again at the next refresh).
  , vOverlayButtons :: [OverlayButton]
    -- ^ The overlay's buttons, in order, with their shortcut keys, and
    --   whether each can be pressed now: a frontend offers them in the viewer's tools menu, and
    --   runs one with 'vOverlayHandler' (whichever tool is selected).
  , vOverlayTimers :: [(String, Int)]
    -- ^ The overlay's @on timer@ blocks, by name, with their intervals in
    --   milliseconds: a frontend runs them with 'vOverlayHandler' while
    --   the viewer's shown (its window open, not minimized, and its
    --   @show if:@ holding), whichever tool is selected.
  , vOverlayHandler :: PixelDims -> Event -> IO (Maybe HandlerRun)
    -- ^ The run of the overlay's block for an event (a button pressed, a
    --   timer's tick), for a view with the given pixel size, to run as a
    --   tool's handler is (its effects applied on the UI thread); nothing
    --   without such a block, or when the overlay can't be built.
  , vListenOverlay :: IO () -> IO (IO ())
    -- ^ Run an action whenever the overlay may need refreshing because
    --   a configuration value changed (never, without an overlay);
    --   returns the action that stops listening. The action shouldn't
    --   run the overlay itself, since it may be called while a value is
    --   being set: it should ask for a refresh later.
  , vBuildToolHandler
      :: Int
      -> SomeContext EventArgument_
      -> ParsedToolScript
      -> IO (Either String ToolDispatcher)
    -- ^ Build a tool's event dispatcher for the given draw layer.  Supplied by
    --   the backend (interpreter or JIT-compiled); see 'ToolRunner'.
  }

-- | Render a 'Viewer's base per-pixel script into an in-memory RGB8 buffer
-- (already downsampled, if requested) and hand it, with the model-space
-- center and pixel size it corresponds to and its pixel dimensions, to the
-- given continuation. This is the shared rendering step behind
-- 'snapshotToFile' (and 'renderViewerBuffer'); it's a separate entry point
-- so that a caller wanting to draw something /on top of/ the base render
-- -- e.g. a tool's recorded 'DrawCommand's -- can do so by drawing into the
-- continuation's buffer before encoding it, without re-deriving any of this
-- per-pixel setup.
--
-- Note that the center\/pixel-size passed to the continuation is always the
-- viewer's own nominal 'vCenter'\/'vPixelSize' (relative to the *final*
-- buffer, whatever its dimensions): downsampling supersamples internally at
-- twice the resolution and half the pixel size, then averages back down,
-- so the buffer handed to the continuation always covers the same
-- model-space extent as the viewer's own 'vSize' at 'vPixelSize' -- this
-- spares a caller doing its own model-space\/pixel-space placement (e.g.
-- compositing tool-drawn annotations) from having to duplicate that
-- halve-then-double arithmetic to find out what coordinate system the
-- buffer it was handed is actually in.
withRenderedViewerBuffer
  :: Viewer
  -> Bool
  -> (ScreenView -> (Word32, Word32) -> Ptr Word8 -> IO a)
  -> IO (Either String (ViewerIssues, a))
withRenderedViewerBuffer viewer downsample withBuffer =
  renderViewerBuffer downsample viewer >>= \case
    Left err -> pure (Left err)
    Right RenderedBuffer{..} -> withForeignPtr rbPixels $ \buf ->
      Right . (rbIssues,) <$>
        withBuffer (ScreenView rbCenter rbPixelSize rbProjection rbCopies) (fromIntegral rbWidth, fromIntegral rbHeight) buf

-- | A viewer's base render: @3 * rbWidth * rbHeight@ bytes of RGB8, with
-- the model-space center and pixel size it was drawn at.
data RenderedBuffer = RenderedBuffer
  { rbPixels    :: ForeignPtr Word8
  , rbWidth     :: Int
  , rbHeight    :: Int
  , rbCenter    :: (Double, Double)
  , rbPixelSize :: (Double, Double)
    -- ^ the width and height of a pixel
  , rbProjection :: Projection
    -- ^ how model points get onto the image (on the plane, or the globe)
  , rbCopies    :: [Projection]
    -- ^ how a tool's drawings get onto it: as 'rbProjection' does, and for
    -- a viewer with a group, in each tile on the screen too (see
    -- 'overlayProjections')
  , rbIssues    :: ViewerIssues
  , rbReport    :: RenderReport
    -- ^ which backend drew it, and why the ones before it didn't
  }

-- | Render a viewer's base per-pixel script at its current size and view,
-- supersampled at twice the size and averaged down when @downsample@ is
-- set. The image is split into horizontal strips, rendered concurrently
-- across every capability (so a program built without @-threaded@, or
-- run with one capability, renders them one after another). Every
-- pixel comes out the same whatever the split, except that a viewer
-- adding points to an unlocked autocolor group colors them in the order
-- they're first seen, which then varies from run to run (see
-- "Actor.Autocolor").
renderViewerBuffer :: Bool -> Viewer -> IO (Either String RenderedBuffer)
renderViewerBuffer = renderViewerBufferAt 1

-- | The point under the pointer, as a viewer's "Show pointer position"
-- shows it: a complex number, or a real viewer's pair of reals, to 14
-- places (lined up, whatever the sign); "…" off the model (as off the
-- globe).
pointerText :: Coordinate -> Maybe (Double, Double) -> String
pointerText coord = \case
  Nothing -> "…"
  Just xy@(x, _) -> let txt = shown xy in if x < 0 then txt else ' ' : txt
  where
    shown :: (Double, Double) -> String
    shown (x, y) = case coord of
      RealCoordinates{} -> printf "(%.14f, %.14f)" x y
      ComplexCoordinate{}
        | y < 0     -> printf "%.14f - %.14f𝑖" x (negate y)
        | otherwise -> printf "%.14f + %.14f𝑖" x y

-- | 'renderViewerBuffer', for a viewer whose pixels are a fraction of the
-- screen's (logical) pixels: @scale@ of them make one, which is what the
-- viewer's code sees as its @pixel_size@ (a frontend drawing at a
-- high-DPI screen's density). A smoothed render's code sees the pixel's
-- size too, not the finer step it's sampled at.
renderViewerBufferAt :: Double -> Bool -> Viewer -> IO (Either String RenderedBuffer)
renderViewerBufferAt scale downsample Viewer{..} = viewerRenderer Viewer{..} >>= \case
  Left err -> pure (Left err)
  Right renderer -> do
      Dimensions (w, h) <- getDynamic vSize
      pixelSize <- getDynamic vPixelSize
      aspect <- getDynamic vAspect
      projection <- viewProjection vOriginalView vView vGlobe vIsometry
      center <- getDynamic vCenter
      let s = if downsample then 2 else 1
          bigW = w * s
          ((x0, y0), (px, py)) = imageGeometry s w h center pixelSize aspect
          -- strips of output rows; enough of them to keep every
          -- capability busy even if some strips are slower than others
          stripRows = max 1 (min 16 (h `div` 64))
          strips = [ (r, min stripRows (h - r)) | r <- [0, stripRows .. h - 1] ]
          geometry = ViewGeometry (bigW, h * s) center (px, py)
      caps <- renderConcurrency
      out <- mallocForeignPtrBytes (3 * w * h)
      result <- runRenderer renderer geometry $ \report BlockFunction{ bfBlock = fn } -> do
        issuesVar <- newMVar mempty
        -- (once a strip gives up, the rest are skipped)
        gaveUp <- newMVar Nothing
        withForeignPtr out $ \outPtr ->
          forPool_ caps strips $ \(row, rows) -> readMVar gaveUp >>= \case
           Just _ -> pure ()
           Nothing -> allocaBytes (3 * bigW * rows * s) $ \big -> do
            fn ViewerArgs
              { vaPoint = (x0, y0)
              , vaOffset = (0, fromIntegral (row * s))
              , vaStep = (px, py)
              , vaPixel = (pixelSize * scale, pixelSize * scale * aspect)
              , vaWidth = fromIntegral bigW
              , vaHeight = fromIntegral (rows * s)
              , vaSubsamples = 1
              , vaBuffer = big } >>= \case
              Left why -> modifyMVar_ gaveUp (pure . (<|> Just why))
              Right issues -> do
                modifyMVar_ issuesVar (pure . (<> issues))
                let dest = outPtr `plusPtr` (3 * w * row)
                if downsample then downsampleRows bigW w rows w big dest
                              else copyBytes dest big (3 * w * rows)
        readMVar gaveUp >>= \case
          Just why -> pure (Left why)
          Nothing -> Right . (, report) <$> readMVar issuesVar
      case result of
        Left report -> pure (Left (fromMaybe "No backend could draw this viewer." (describeRenderReport report)))
        Right (issues, report) -> do
          copies <- overlayProjections Viewer{..} projection center pixelSize (w, h)
          pure (Right (RenderedBuffer out w h center (pixelSize, pixelSize * aspect) projection copies issues report))

-- | Where a viewer's image is, @s@ times as fine as the viewer's pixels
-- each way (2, to smooth it; @w@ by @h@ of the viewer's pixels): its
-- first pixel's point, and the step from one pixel to the next.
imageGeometry :: Int -> Int -> Int -> (Double, Double) -> Double -> Double
              -> ((Double, Double), (Double, Double))
imageGeometry s w h (cx, cy) pixelSize aspect =
  let bigW = w * s
      px = pixelSize / fromIntegral s
      py = px * aspect
  in ((cx - fromIntegral bigW * px / 2, cy + fromIntegral (h * s) * py / 2), (px, py))

-- | A piece of a viewer's image: its first pixel's column and row, and
-- its width and height, in pixels; and whether it's a coarse pass of it.
data ImagePiece = ImagePiece { ipX :: !Int, ipY :: !Int, ipWidth :: !Int, ipHeight :: !Int, ipCoarse :: !Bool }
  deriving (Eq, Ord, Show)

-- | How to render an image progressively ('renderProgressively',
-- 'renderProgressivelyInto').
data Progressive = Progressive
  { prPieceSize :: Int
    -- ^ the pieces' size (each square, but at the right and bottom edges)
  , prConcurrency :: Int
    -- ^ how many pieces to render at once
  , prPaced :: Bool
    -- ^ with a backend that has a pace ('bfPace', the GPU's): sizes the
    --   pieces by it, and has only so many going at once, so that a render
    --   that's dropped soon stops
  , prScale :: Double
    -- ^ how many of the viewer's pixels make one of the screen's (as for
    --   'renderViewerBufferAt')
  , prSmooth :: Bool
    -- ^ smoothed, as 'renderViewerBuffer' smooths: a last pass
  , prShown :: Int -> Int -> Bool
    -- ^ which pieces (by column and row, in pieces) already show
    --   something (the last image, moved into this view): they skip the
    --   coarse passes
  , prStale :: IO Bool
    -- ^ whether the render's no longer wanted: asked before each piece's
    --   pass, and once it says so, the rest of the render is skipped
  , prStarted :: RenderedBuffer -> IO ()
    -- ^ ('renderProgressively' only) the image it's drawing, before it
    --   draws anything (its issues aren't counted yet)
  , prCovered :: IO ()
    -- ^ every piece shows something: it's shown, or its first pass is
    --   done (at once, if every piece is shown)
  , prDrawn :: ImagePiece -> IO ()
    -- ^ a pass of a piece is in the image
  , prBackend :: RenderReport -> IO ()
    -- ^ a backend is starting the render (with why the ones before it
    --   didn't draw it: one may have given up on it part way, leaving
    --   its passes in the image until they're drawn over), or none will
    --   ('rrBackend' is Nothing: the image is left as it is)
  }

-- | What a progressive render draws ('renderProgressivelyInto'): an
-- image of a size, of a view (its center, a pixel's width, and its height
-- over its width), in a buffer of RGB rows reached through 'itWith' (so a
-- frontend can share it with whatever reads it), some of whose pixels may
-- show something already ('itFinals': a byte a pixel), which coarse passes
-- leave alone: 1 if it's final (the background off a globe), more if it's
-- worth keeping (the last picture's, moved): its quality, of 255 (see
-- 'Actor.Viewer.Reprojection.worthKeeping'). The render's own passes'
-- qualities go there too, but for the CPU's coarse ones (which are drawn
-- over each other).
data ImageTarget = ImageTarget
  { itWidth :: Int
  , itHeight :: Int
  , itCenter :: (Double, Double)
  , itPixelSize :: Double
  , itAspect :: Double
  , itWith :: (Ptr Word8 -> IO ()) -> IO ()
  , itFinals :: Maybe (ForeignPtr Word8)
  }

-- | Render a viewer's image progressively, in pieces and passes, as the
-- desktop app's tiles are (see 'renderProgressivelyInto'). Each pixel's
-- point is the image's origin plus its index ('vaOffset'), so once it's
-- done the image is just what 'renderViewerBufferAt' renders, to the
-- byte. Nothing, if it's abandoned ('prStale').
renderProgressively :: Progressive -> Viewer -> IO (Either String (Maybe RenderedBuffer))
renderProgressively pr Viewer{..} = meanwhileRenderer Viewer{..} >>= \case
    Left err -> pure (Left err)
    Right renderer -> do
      Dimensions (w, h) <- getDynamic vSize
      pixelSize <- getDynamic vPixelSize
      aspect <- getDynamic vAspect
      projection <- viewProjection vOriginalView vView vGlobe vIsometry
      center <- getDynamic vCenter
      out <- mallocForeignPtrBytes (max 1 (3 * w * h))
      copies <- overlayProjections Viewer{..} projection center pixelSize (w, h)
      let image = RenderedBuffer out w h center (pixelSize, pixelSize * aspect) projection copies mempty
                                 (RenderReport Nothing [])
      prStarted pr image
      reportVar <- newIORef (RenderReport Nothing [])
      done <- renderProgressivelyInto pr { prBackend = \r -> writeIORef reportVar r >> prBackend pr r }
                (ImageTarget w h center pixelSize aspect (withForeignPtr out) Nothing) renderer
      report <- readIORef reportVar
      pure $ case rrBackend report of
        Nothing -> Left (fromMaybe "No backend could draw this viewer." (describeRenderReport report))
        Just _ -> Right ((\issues -> image { rbIssues = issues, rbReport = report }) <$> done)

-- | Render an image progressively, with a viewer's block function (its
-- values bound), in pieces and passes, for both apps (in the order of
-- 'Task.Block.progressivePlan': coarse passes over what isn't shown yet,
-- then every piece at full resolution, then, smoothed, at twice that; a
-- backend fast enough to skip the coarse passes, the GPU's, says so with
-- 'bfCoarse', and draws in bigger pieces). On a coarse pass, a square
-- doesn't cover the target's final pixels, and a square whose sample is a
-- final pixel takes its color from the one of its pixels nearest its
-- middle that isn't, so that the edge of what's final (as a globe's) is
-- as sharp in the coarse passes as in the end. The issues the viewer's
-- code ran into, or Nothing if it's abandoned ('prStale'). It's drawn by
-- the first of the renderer's backends that will ('runRenderer', and
-- 'prBackend'); if none will, the image is left as it is, with no issues.
renderProgressivelyInto :: Progressive -> ImageTarget -> Renderer -> IO (Maybe ViewerIssues)
renderProgressivelyInto pr target renderer = do
  let geometry = ViewGeometry (itWidth target, itHeight target) (itCenter target)
                              (itPixelSize target, itPixelSize target * itAspect target)
  runRenderer renderer geometry (\report bf -> prBackend pr report >> renderPassesInto pr target bf) >>= \case
    Left report -> Just mempty <$ prBackend pr report
    Right done -> pure done

-- | 'renderProgressivelyInto', with one backend's block function: Left if
-- it gives up on the render (the pieces being rendered then finish, and
-- the rest are skipped).
renderPassesInto :: Progressive -> ImageTarget -> BlockFunction
                 -> IO (Either Decline (Maybe ViewerIssues))
renderPassesInto Progressive{..} ImageTarget{..} BlockFunction{ bfBlock = fn, bfCoarse, bfPace } = do
  issuesVar <- newMVar mempty
  abandoned <- newIORef False
  gaveUp <- newMVar Nothing
  -- (the finest pass in the image so far of each piece of the usual size:
  -- passes run a few at a time, so a coarse pass can finish after a
  -- full-resolution one, which it mustn't then cover; and the GPU's pieces
  -- are of several sizes)
  finest <- newMVar (Map.empty :: Map.Map (Int, Int) Int)
  let (w, h) = (itWidth, itHeight)
      -- write a pass of a rectangle into the image, but for the pieces of
      -- it (of the usual size) that aren't wanted, or that something finer
      -- is in already; the pieces written
      commit wanted (x0, pw) (y0, ph) rate write = modifyMVar finest $ \m -> do
        let pieces = [ (x, min prPieceSize (x0 + pw - x), y, min prPieceSize (y0 + ph - y))
                     | y <- [y0, y0 + prPieceSize .. y0 + ph - 1], x <- [x0, x0 + prPieceSize .. x0 + pw - 1] ]
            due = [ q | q@(x, _, y, _) <- pieces, wanted (x `div` prPieceSize) (y `div` prPieceSize)
                      , maybe True (< rate) (Map.lookup (x, y) m) ]
        if length due == length pieces then write (x0, pw, y0, ph) else mapM_ write due
        pure (foldl (\m' (x, _, y, _) -> Map.insert (x, y) rate m') m due, due)
      -- (the quality of what's drawn in a rectangle: not over the background)
      setMarks q (x0, pw, y0, ph) = forM_ itFinals $ \marks -> withForeignPtr marks $ \mp ->
        forM_ [ v * w + u | v <- [y0 .. y0 + ph - 1], u <- [x0 .. x0 + pw - 1] ] $ \i ->
          peekByteOff @Word8 mp i >>= \m -> unless (m == 1) (pokeByteOff mp i (q :: Word8))
      commitAll xs ys rate write = () <$ commit (\_ _ -> True) xs ys rate write
      pixel = (itPixelSize * prScale, itPixelSize * prScale * itAspect)
      (origin1, (px, py)) = imageGeometry 1 w h itCenter itPixelSize itAspect
      (origin2, step2) = imageGeometry 2 w h itCenter itPixelSize itAspect
      call origin (ox, oy) step (bw, bh) buf =
        fn ViewerArgs { vaPoint = origin, vaOffset = (fromIntegral ox, fromIntegral oy)
                      , vaStep = step, vaPixel = pixel
                      , vaWidth = fromIntegral bw, vaHeight = fromIntegral bh
                      , vaSubsamples = 1, vaBuffer = buf } >>= \case
          Right issues -> modifyMVar_ issuesVar (pure . (<> issues))
          Left why -> modifyMVar_ gaveUp (pure . (<|> Just why))
      -- (what a pixel is: see 'itFinals')
      mark :: Int -> Int -> IO Word8
      mark = case itFinals of
        Nothing -> \_ _ -> pure 0
        Just m -> \u v -> withForeignPtr m (\mp -> peekByteOff @Word8 mp (v * w + u))
      isFinal u v = (== 1) <$> mark u v
      isKept u v = (/= 0) <$> mark u v
      piece rate (x0, pw) (y0, ph)
        -- smoothed: the piece at twice the size, averaged down
        | rate > 0 = allocaBytes (3 * 4 * pw * ph) $ \big -> do
            call origin2 (2 * x0, 2 * y0) step2 (2 * pw, 2 * ph) big
            commitAll (x0, pw) (y0, ph) rate $ \(x, cw, y, ch) -> setMarks 255 (x, cw, y, ch) >> itWith (\outPtr ->
              downsampleRows (2 * pw) cw ch w (big `plusPtr` (3 * (2 * (x - x0) + 2 * pw * 2 * (y - y0))))
                             (outPtr `plusPtr` (3 * (y * w + x))))
        -- at full resolution, a pixel a sample
        | rate == 0 = allocaBytes (3 * pw * ph) $ \small -> do
            call origin1 (x0, y0) (px, py) (pw, ph) small
            commitAll (x0, pw) (y0, ph) rate $ \(x, cw, y, ch) -> setMarks 255 (x, cw, y, ch) >> itWith (\outPtr -> forM_ [0 .. ch - 1] $ \j ->
              copyBytes (outPtr `plusPtr` (3 * ((y + j) * w + x))) (small `plusPtr` (3 * (pw * (y - y0 + j) + x - x0))) (3 * cw))
        -- coarse: a sample a skip x skip square
        | otherwise = do
            let skip = 2 ^ negate rate :: Int
                (cw, ch) = (pw `div` skip, ph `div` skip)
            allocaBytes (3 * cw * ch) $ \small -> do
              call origin1 (x0 `div` skip, y0 `div` skip)
                   (px * fromIntegral skip, py * fromIntegral skip) (cw, ch) small
              case itFinals of
                -- (each sample's color across its square, row by row)
                Nothing -> allocaBytes (3 * pw) $ \line -> commitAll (x0, pw) (y0, ph) rate $ \_ -> itWith $ \outPtr ->
                  forM_ [0 .. ch - 1] $ \j -> do
                    let row = small `plusPtr` (3 * cw * j)
                    forM_ [0 .. cw - 1] $ \i -> forM_ [0 .. skip - 1] $ \d ->
                      copyBytes (line `plusPtr` (3 * (skip * i + d))) (row `plusPtr` (3 * i)) 3
                    forM_ [0 .. skip - 1] $ \d ->
                      copyBytes (outPtr `plusPtr` (3 * ((y0 + skip * j + d) * w + x0))) line (3 * pw)
                -- (around what's final: see above)
                Just _ -> do
                  forM_ [ (i, j) | j <- [0 .. ch - 1], i <- [0 .. cw - 1] ] $ \(i, j) -> do
                    let (u, v) = (x0 + skip * i, y0 + skip * j)
                    sampleFinal <- isFinal u v
                    when sampleFinal $ do
                      let square = [ (u + du, v + dv) | dv <- [0 .. skip - 1], du <- [0 .. skip - 1] ]
                          (cu, cv) = (fromIntegral u + fromIntegral skip / 2 - 0.5, fromIntegral v + fromIntegral skip / 2 - 0.5) :: (Double, Double)
                          dist (a, b) = (fromIntegral a - cu) ^ (2 :: Int) + (fromIntegral b - cv) ^ (2 :: Int)
                      unfinal <- filterM (fmap not . uncurry isFinal) square
                      case sortOn dist unfinal of
                        [] -> pure ()
                        (fu, fv) : _ -> call origin1 (fu, fv) (px, py) (1, 1) (small `plusPtr` (3 * (j * cw + i)))
                  commitAll (x0, pw) (y0, ph) rate $ \_ -> itWith $ \outPtr -> forM_ [ (i, j) | j <- [0 .. ch - 1], i <- [0 .. cw - 1] ] $ \(i, j) ->
                    forM_ [ (x0 + skip * i + du, y0 + skip * j + dv) | dv <- [0 .. skip - 1], du <- [0 .. skip - 1] ] $ \(u, v) -> do
                      kept <- isKept u v
                      unless kept $ copyBytes (outPtr `plusPtr` (3 * (v * w + u))) (small `plusPtr` (3 * (j * cw + i))) 3
      -- The GPU's coarse pass: a sample a skip x skip square, over a
      -- rectangle of any size, in the pieces of it that don't show anything
      -- yet; the pieces it's in. (Around what's final, a square whose sample
      -- is final takes a neighbor's color.)
      coarsePass skip (x0, pw) (y0, ph) = do
        let (cw, ch) = ((pw + skip - 1) `div` skip, (ph + skip - 1) `div` skip)
            rate = negate skip
        allocaBytes (3 * cw * ch) $ \small -> do
          call origin1 (x0 `div` skip, y0 `div` skip)
               (px * fromIntegral skip, py * fromIntegral skip) (cw, ch) small
          let sample i j = small `plusPtr` (3 * (cw * j + i)) :: Ptr Word8
          fmap (map (\(x, qw, y, qh) -> ImagePiece x y qw qh True)) $
            commit (\c q -> not (prShown c q)) (x0, pw) (y0, ph) rate $ \(x, qw, y, qh) -> itWith $ \outPtr -> case itFinals of
              Nothing -> allocaBytes (3 * qw) $ \line -> forM_ [(y - y0) `div` skip .. (y - y0 + qh - 1) `div` skip] $ \jj -> do
                forM_ [0 .. qw - 1] $ \u -> copyBytes (line `plusPtr` (3 * u)) (sample ((x - x0 + u) `div` skip) jj) 3
                forM_ [max y (y0 + jj * skip) .. min (y + qh) (y0 + (jj + 1) * skip) - 1] $ \v ->
                  copyBytes (outPtr `plusPtr` (3 * (v * w + x))) line (3 * qw)
              Just _ -> forM_ [ (u, v) | v <- [y .. y + qh - 1], u <- [x .. x + qw - 1] ] $ \(u, v) -> do
                kept <- isKept u v
                unless kept $ do
                  let (si, sj) = ((u - x0) `div` skip, (v - y0) `div` skip)
                      near = [ (a, b) | (da, db) <- [(0, 0), (1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (-1, 1), (1, -1), (-1, -1)]
                                      , let (a, b) = (si + da, sj + db), a >= 0, b >= 0, a < cw, b < ch
                                      , x0 + a * skip < w, y0 + b * skip < h ]
                      drawnAt (a, b) = not <$> isFinal (x0 + a * skip) (y0 + b * skip)
                      firstOf = \case
                        [] -> pure Nothing
                        q : qs -> drawnAt q >>= \case { True -> pure (Just q); False -> firstOf qs }
                  firstOf near >>= mapM_ (\(a, b) -> do
                    copyBytes (outPtr `plusPtr` (3 * (v * w + u))) (sample a b) 3
                    setMarks (round (255 * coarseQuality)) (u, 1, v, 1))
  -- (a backend without its own coarse passes, the GPU's, draws in bigger
  -- pieces, each of 4 x 4 of the usual ones, if its pace doesn't say fewer:
  -- so each costs less to start; one is shown if all of its usual ones are)
  pace <- maybe (pure Nothing) readPace bfPace
  let paced = prPaced && isJust bfPace
      samplesAPixel = if prSmooth then 4 else 1
      k | bfCoarse = 1
        | paced = pieceFactor pieceTime pace prPieceSize samplesAPixel
        | otherwise = 4
      size = k * prPieceSize
      shown c r = and [ prShown (k * c + i) (k * r + j) | i <- [0 .. k - 1], j <- [0 .. k - 1] ]
      usual = [ (c, r) | r <- [0 .. (h - 1) `div` prPieceSize], c <- [0 .. (w - 1) `div` prPieceSize] ]
      -- (one coarse pass, of squares the same size on any screen, if it'd be
      -- a while before everything showed something without it)
      skip = if prScale >= 1.5 then 8 else 4 :: Int
      coarse = isJust bfPace && not bfCoarse && maybe True (slowToCover (w * h)) pace
               && not (null unshown)
      coarseSize = 128 * skip
      -- (each cut down to the part that isn't shown yet)
      coarseUnits = [ Work 1 (Just skip) 0 (x0, x1 - x0) (y0, y1 - y0)
                    | coarse, y <- [0, coarseSize .. h - 1], x <- [0, coarseSize .. w - 1]
                    , let missing = [ (c * prPieceSize, r * prPieceSize) | (c, r) <- unshown
                                    , c * prPieceSize >= x, c * prPieceSize < x + coarseSize
                                    , r * prPieceSize >= y, r * prPieceSize < y + coarseSize ]
                    , not (null missing)
                    , let (x0, y0) = (minimum (map fst missing), minimum (map snd missing))
                          x1 = min w (maximum (map fst missing) + prPieceSize)
                          y1 = min h (maximum (map snd missing) + prPieceSize) ]
      unshown = [ q | q <- usual, not (uncurry prShown q) ]
  plan <- progressivePlan bfCoarse size (if prSmooth then 1 else 0) w h shown
  let fine = [ Work (if isFirst && not coarse then 1 else 0) Nothing rate (size * x, pw) (size * y, ph)
             | (isFirst, rate, (x, pw), (y, ph)) <- plan ]
      -- (the same, gathered into bigger pieces, to be drawn whole once the
      -- render's been going on a while: see 'takeWork')
      bigger = pieceFactor calmPieceTime pace prPieceSize samplesAPixel * prPieceSize
      units = map single coarseUnits ++ (if paced && bigger > size then gather bigger (w, h) fine else map single fine)
      firsts = length coarseUnits + sum (map wkFirsts fine)
  firstsLeft <- newMVar firsts
  when (firsts == 0) prCovered
  gate <- newGate (if paced then samplesAhead pace <|> Just (4 * size * size) else Nothing)
  began <- getMonotonicTime
  todo <- newMVar units
  -- (when the first fine piece began, and the samples in them)
  fineBegan <- newIORef Nothing
  samplesDrawn <- newMVar (0 :: Int)
  let next = do
        now <- getMonotonicTime
        modifyMVar todo (pure . takeWork (paced && now - began >= calmAfter))
  forPoolFrom_ prConcurrency next $ \(Work nFirsts square rate xs@(x0, pw) ys@(y0, ph)) -> do
   let samples = case square of
         Just n -> (pw `div` n + 1) * (ph `div` n + 1)
         Nothing -> pw * ph * (if rate > 0 then 4 else 1)
   throughGate gate samples $ do
    -- (once it's stale, the rest is skipped: the pieces being rendered
    -- still finish)
    stop <- readIORef abandoned >>= \case
      True -> pure True
      False -> readMVar gaveUp >>= \case
        Just _ -> pure True
        Nothing -> prStale >>= \s -> s <$ when s (writeIORef abandoned True)
    unless stop $ do
      case square of
        Just n -> coarsePass n xs ys >>= mapM_ prDrawn
        Nothing -> do
          now <- getMonotonicTime
          atomicModifyIORef' fineBegan (\t -> (t <|> Just now, ()))
          piece rate xs ys
          modifyMVar_ samplesDrawn (pure . (+ samples))
          prDrawn (ImagePiece x0 y0 pw ph (rate < 0))
      when (nFirsts > 0) $ do
        remaining <- modifyMVar firstsLeft (\n -> pure (n - nFirsts, n - nFirsts))
        when (remaining == 0) prCovered
  forM_ bfPace $ \p -> readIORef fineBegan >>= mapM_ (\t -> do
    ended <- getMonotonicTime
    samples <- readMVar samplesDrawn
    notePace p samples (ended - t))
  readMVar gaveUp >>= \case
    Just why -> pure (Left why)
    Nothing -> readIORef abandoned >>= \case
      True -> pure (Right Nothing)
      False -> Right . Just <$> readMVar issuesVar

-- | A piece of a render's work: how many of the first passes it is (see
-- 'prCovered'), the squares' size, if it's the GPU's coarse pass, or else
-- its pass's rate, and its columns (the first, and how many) and rows.
data Work = Work
  { wkFirsts :: !Int
  , _wkSquare :: !(Maybe Int)
  , wkRate :: !Int
  , wkColumns :: !(Int, Int)
  , wkRows :: !(Int, Int)
  }

-- | Some pieces; and the piece that's all of them, if they make one up.
data WorkPieces = WorkPieces (Maybe Work) [Work]

single :: Work -> WorkPieces
single u = WorkPieces Nothing [u]

-- | Gather the pieces of each pass into bigger ones, in an image of a size.
gather :: Int -> (Int, Int) -> [Work] -> [WorkPieces]
gather bigger (w, h) = concatMap pass . groupBy ((==) `on` wkRate)
  where
    pass us =
      let place u = (fst (wkColumns u) `div` bigger, fst (wkRows u) `div` bigger)
          groups = Map.fromListWith (flip (++)) [ (place u, [u]) | u <- us ]
      in [ WorkPieces (whole q g) g | q <- nubOrd (map place us), Just g <- [Map.lookup q groups] ]
    whole (c, r) g = case g of
      u : _ : _ | sum [ snd (wkColumns x) * snd (wkRows x) | x <- g ] == bw * bh ->
        Just u { wkFirsts = sum (map wkFirsts g), wkColumns = (bigger * c, bw), wkRows = (bigger * r, bh) }
      _ -> Nothing
      where bw = min bigger (w - bigger * c)
            bh = min bigger (h - bigger * r)

-- | The next piece to draw: whole, if they're to be drawn so, and none of
-- its parts has been already.
takeWork :: Bool -> [WorkPieces] -> ([WorkPieces], Maybe Work)
takeWork calm = \case
  [] -> ([], Nothing)
  WorkPieces (Just u) _ : rest | calm -> (rest, Just u)
  WorkPieces _ [] : rest -> takeWork calm rest
  WorkPieces _ (u : us) : rest -> (WorkPieces Nothing us : rest, Just u)

-- | Average each 2x2 block of a @bigW@-pixel-wide RGB8 buffer down to
-- one pixel of a @w@-pixel-wide piece of one whose rows are @stride@
-- pixels apart, for @rows@ output rows.
downsampleRows :: Int -> Int -> Int -> Int -> Ptr Word8 -> Ptr Word8 -> IO ()
downsampleRows bigW w rows stride big dest =
  forM_ [0 .. rows - 1] $ \j -> forM_ [0 .. w - 1] $ \i -> forM_ [0, 1, 2] $ \k -> do
    let ix = 3 * (2 * i) + 3 * bigW * (2 * j) + k
        at o = fromIntegral <$> peekElemOff big o :: IO Word16
    c1 <- at ix
    c2 <- at (ix + 3)
    c3 <- at (ix + 3 * bigW)
    c4 <- at (ix + 3 * bigW + 3)
    pokeElemOff dest (3 * i + 3 * stride * j + k) (fromIntegral ((c1 + c2 + c3 + c4 + 2) `div` 4))

-- | Show a complex viewer's points on the plane or on the sphere,
-- keeping the point in the middle of the view there: on the sphere,
-- the globe turns to face it; on the plane, the view is centered on the
-- point the globe faced (or 0, if that was ∞). Each starts at the zoom
-- the script gives it.
--
-- A viewer of the hyperbolic plane can switch between its displays, the
-- disk and the half-plane, keeping its view (and each display starting at
-- its own zoom: see 'displayScreen'); no other viewer can
-- show the hyperbolic plane, nor one that does the plane or the sphere.
switchView :: Viewer -> ViewKind -> IO ()
switchView v kind = do
  old <- getDynamic (vView v)
  case (hyperbolicDisplay old, hyperbolicDisplay kind) of
    (Just a, Just b) | a /= b -> do
      Dimensions (_, h) <- getDynamic (vSize v)
      let pick = case b of { DiskDisplay -> fst; HalfPlaneDisplay -> snd }
          (c, px) = displayScreen b h (pick (vOriginalHyperbolicPixelSizes v))
      setValue' (vCenter v) c
      setValue' (vPixelSize v) px
      setValue' (vView v) kind
    -- (a viewer shows the plane or the sphere for good)
    _ -> pure ()

-- | Center a viewer's view on a point: on the sphere, turn the globe to
-- face it; in the hyperbolic plane, move the view to show the (model)
-- point in the middle of the window (at the same zoom: the disk centered
-- in the window, or the half-plane's real axis along its bottom edge).
centerViewOn :: Viewer -> (Double, Double) -> IO ()
centerViewOn v c = getDynamic (vView v) >>= \kind -> case (kind, hyperbolicDisplay kind) of
  (_, Just display) -> do
    Dimensions (_, h) <- getDynamic (vSize v)
    px <- getDynamic (vPixelSize v)
    let middle = case display of
          DiskDisplay -> (0, 0)
          HalfPlaneDisplay -> axisAtBottom h px (0, 0)
    setValue' (vIsometry v) =<< reducedView v (viewShowing (hyperbolicModel (vOriginalView v)) display c middle)
    setValue' (vCenter v) middle
  (PlaneView, _) -> setValue' (vCenter v) c
  (SphereView, _) -> do
    g <- getDynamic (vGlobe v)
    setValue' (vGlobe v) (globeFacingRolled c (globeTurn g) (globeZoom g))
  (_, Nothing) -> pure ()

-- | For a viewer with a group, the group's element that reduces a view
-- (see 'Actor.Viewer.Group.viewReduction'), as it moves views; otherwise,
-- leaving views as they are.
viewReductionFor :: Viewer -> Isometry -> IO (Isometry -> Isometry)
viewReductionFor v iso = maybe (pure True) getDynamic (vTiled v) >>= \tiled -> case vGroup v of
  -- (showing only the fundamental domain, the view stays where it's
  -- moved, so the domain doesn't jump as the view crosses its sides)
  Just d | tiled -> getDynamic d <&> \fd -> viewReduction (hyperbolicModel (vOriginalView v)) fd iso
  _ -> pure id

-- | A view, reduced by a viewer's group (if it has one).
reducedView :: Viewer -> Isometry -> IO Isometry
reducedView v iso = viewReductionFor v iso <&> ($ iso)

-- | Move a viewer's view as dragging it would (the Navigate tool), so
-- that the model point @p@ ends up where @q@ is shown now: on the plane,
-- by moving the center; on the sphere, by turning the globe
-- (trackball-style); in the disk, by the hyperbolic translation that
-- keeps the point under the pointer. Both points must be visible.
dragView :: Viewer -> (Double, Double) -> (Double, Double) -> IO (Either String ())
dragView v p@(px, py) q@(qx, qy) = getDynamic (vView v) >>= \kind -> case kind of
  _ | Just display <- hyperbolicDisplay kind -> do
    iso <- getDynamic (vIsometry v)
    let model = hyperbolicModel (vOriginalView v)
    case (modelToScreenH model display iso p, modelToScreenH model display iso q) of
      (Just sp, Just sq) -> Right () <$ (setValue' (vIsometry v) =<< reducedView v (dragOnDisplay display iso sp sq))
      _ -> pure (Left "both points must be shown")
  PlaneView -> do
    (cx, cy) <- getDynamic (vCenter v)
    setValue' (vCenter v) (cx + px - qx, cy + py - qy)
    pure (Right ())
  SphereView -> do
    g <- getDynamic (vGlobe v)
    case (planeToScreen g p, planeToScreen g q) of
      (Just sp, Just sq) -> Right () <$ setValue' (vGlobe v) (trackballGlobe g sp sq)
      _ -> pure (Left "both points must be on the visible side of the globe")
  _ -> pure (Right ())

-- | The projections a viewer's tools' drawings are drawn with: its own,
-- and for a viewer with a group, one for each tile of the group's polygon
-- that's on the screen (and large enough there, but not much larger than the polygon), so that the
-- drawings are repeated in each (see 'Actor.Viewer.Group.tileViews'). Given
-- the screen's middle, pixel size, and size in pixels.
overlayProjections :: Viewer -> Projection -> (Double, Double) -> Double -> (Int, Int) -> IO [Projection]
overlayProjections v proj c px wh = do
  tiled <- maybe (pure True) getDynamic (vTiled v)
  if tiled then tiledProjections v proj c px wh else pure [proj]

tiledProjections :: Viewer -> Projection -> (Double, Double) -> Double -> (Int, Int) -> IO [Projection]
tiledProjections v proj (cx, cy) px (w, h) = case (proj, vGroup v) of
  -- (with a lattice, a copy moved to each tile: see 'latticeShifts')
  (FlatProjection, _) | Just ld <- vLattice v -> getDynamic ld <&> \case
    Nothing -> [proj]
    Just lat -> [ if d == (0, 0) then FlatProjection else ShiftedProjection d
                | d <- latticeShifts lat (cx, cy) (fromIntegral w / 2 * px, fromIntegral h / 2 * px) 2500 ]
  (HyperbolicProjection model display iso, Just d) -> do
    fd <- getDynamic d
    let halfW = fromIntegral w / 2 * px
        halfH = fromIntegral h / 2 * px
        visible (x, y) r = abs (x - cx) <= halfW + r && abs (y - cy) <= halfH + r
    pure (map (HyperbolicProjection model display) (tileViews model display fd iso visible (0.03, 2) 2000))
  _ -> pure [proj]

-- | How a viewer's model points get onto its screen now.
-- (A hyperbolic viewer's model is the one its script's view names.)
viewProjection :: ViewKind -> Variable ViewKind -> Variable Globe -> Variable Isometry -> IO Projection
viewProjection originalView viewV globeV isometryV = getDynamic viewV >>= \kind -> case (kind, hyperbolicDisplay kind) of
  (_, Just display) -> HyperbolicProjection (hyperbolicModel originalView) display <$> getDynamic isometryV
  (SphereView, _) -> GlobeProjection <$> getDynamic globeV
  _ -> pure FlatProjection

-- | Render a viewer to a PNG file, returning any issues the render ran into.
snapshotToFile :: Viewer -> Bool -> FilePath -> IO (Either String ViewerIssues)
snapshotToFile viewer downsample path =
  fmap fst <$>
    withRenderedViewerBuffer viewer downsample (\_ dim buf -> encodeBufferToPngFile dim buf path)

onParameterChanges :: Viewer -> IO () -> IO (IO ())
onParameterChanges = vListen

-- | A viewer's compiled script. Given the configuration's values, it
-- gives a function rendering a block of pixels with them, reporting any
-- problems the script ran into along the way. A render binds the values
-- once and then renders its many blocks, often concurrently: the backend
-- prepares the values for its code (say, copying a list into the layout
-- compiled code reads) when they're bound, not for every block. What's
-- prepared lives as long as the block function does.
newtype ViewerFunction env =
  ViewerFunction (Context HaskellValue env -> IO (ViewerArgs -> IO ViewerIssues))

-- | Render one block with a viewer function, binding the values just for
-- it. (A render of many blocks should bind them once instead.)
runViewerFunction :: ViewerFunction env -> Context HaskellValue env -> ViewerArgs -> IO ViewerIssues
runViewerFunction (ViewerFunction bind) args block = bind args >>= ($ block)

-- | Where a render is, as a backend judges whether it can draw it
-- ('bfView'): its image's size in pixels, its center, and a pixel's
-- width and height (all as the render samples it: a smoothed render's
-- pixels are half the viewer's).
data ViewGeometry = ViewGeometry
  { vgSize   :: (Int, Int)
  , vgCenter :: (Double, Double)
  , vgPixel  :: (Double, Double)
  } deriving (Eq, Show)

-- | A backend's block function, its values bound: whether it'll draw a
-- view at all, and the function drawing each block of it, which can give
-- up on the render (GPU_PLAN.md, "Declining"), so that the next backend
-- draws it from scratch.
data BlockFunction = BlockFunction
  { bfView   :: ViewGeometry -> Maybe Decline
  , bfBlock  :: ViewerArgs -> IO (Either Decline ViewerIssues)
  , bfCoarse :: Bool
    -- ^ whether a progressive render starts with coarse passes (the
    --   CPU's do; the GPU's start at full resolution)
  , bfPace :: Maybe Pace
    -- ^ how fast it draws this viewer, if it keeps track (the GPU's do)
  }

-- | What a backend compiles a viewer to: given the configuration's
-- values, its block function (as 'ViewerFunction', which a backend that
-- never declines a view or a render can be: 'cpuViewer').
newtype CompiledViewer env =
  CompiledViewer (Context HaskellValue env -> IO BlockFunction)

-- | A viewer function that draws every view, and never gives up.
cpuViewer :: ViewerFunction env -> CompiledViewer env
cpuViewer (ViewerFunction bind) = CompiledViewer $ \args -> do
  fn <- bind args
  pure BlockFunction { bfView = const Nothing, bfBlock = fmap Right . fn, bfCoarse = True, bfPace = Nothing }

-- | A viewer compiled (on demand, once) by each of the platform's
-- backends ('bViewerCompilers'), or why that backend declined it.
newtype ViewerChain env = ViewerChain [(BackendId, Later (Either Decline (CompiledViewer env)))]

-- | A render's backends, in the order to try them ('runRenderer'): each
-- one's block function, with the render's values bound, or why it
-- declined the viewer. Each is compiled and bound only when it's tried.
newtype Renderer = Renderer [(BackendId, IO (Either Decline BlockFunction))]

-- | A viewer's renderer for its configuration's values now, in its order
-- ('effectiveOrder'); or why the viewer can't render now (a configuration
-- value has an error). It waits for a backend to compile the viewer, for
-- as long as that takes.
viewerRenderer :: Viewer -> IO (Either String Renderer)
viewerRenderer = viewerRendererWith (\_ -> fmap Just . await)

-- | 'viewerRenderer', for the screen: a backend that's taking a while to
-- compile the viewer ('preparingTime') is passed over meanwhile ('Preparing'),
-- and no other that does so in the background is started. If none of the
-- rest will draw it, it's waited for after all.
meanwhileRenderer :: Viewer -> IO (Either String Renderer)
meanwhileRenderer viewer = do
  preparing <- newIORef False
  let quick :: forall a. BackendId -> Later a -> IO (Maybe a)
      quick b later
        | compilesBehind b = do
            waiting <- readIORef preparing
            r <- if waiting then resultSoFar later else awaitUntil preparingTime later
            when (isNothing r) (writeIORef preparing True)
            pure r
        | otherwise = Just <$> await later
  first' <- viewerRendererWith quick viewer
  anyway <- viewerRenderer viewer
  pure $ do
    Renderer tries <- first'
    Renderer waited <- anyway
    pure (Renderer (tries ++ [ t | t@(b, _) <- waited, compilesBehind b ]))

-- | How long (in seconds) a backend has to compile a viewer before another
-- draws it meanwhile.
preparingTime :: Double
preparingTime = 0.3

viewerRendererWith :: (forall a. BackendId -> Later a -> IO (Maybe a)) -> Viewer -> IO (Either String Renderer)
viewerRendererWith obtain Viewer{..} = case vCodeWithArgs of
  CodeWithArgs getArgs _ (ViewerChain chain) -> getArgs >>= \case
    Left err -> pure (Left err)
    Right args -> do
      order <- effectiveOrder <$> getDynamic backendPreference <*> getDynamic vBackendOverride
      pure $ Right $ Renderer
        [ (b, obtain b compiled >>= maybe (pure (Left Preparing)) (traverse (\(CompiledViewer bind) -> bind args)))
        | b <- order, Just compiled <- [lookup b chain] ]

-- | Do something once a backend has compiled a viewer (or won't).
whenPrepared :: Viewer -> BackendId -> IO () -> IO ()
whenPrepared Viewer{..} b act = case vCodeWithArgs of
  CodeWithArgs _ _ (ViewerChain chain) -> forM_ (lookup b chain) (`whenDone` act)

-- | The backends known not to draw a viewer, and why: those that have
-- declined to compile it, and those that declined the last render.
viewerDeclines :: Viewer -> Maybe RenderReport -> IO [(BackendId, Decline)]
viewerDeclines Viewer{..} report = case vCodeWithArgs of
  CodeWithArgs _ _ (ViewerChain chain) -> do
    compiled <- fmap concat . forM chain $ \(b, later) -> resultSoFar later <&> \case
      Just (Left why) -> [(b, why)]
      _ -> []
    let rendered = [ (b, why) | Just RenderReport{..} <- [report], (b, why@(Decline _)) <- rrDeclined
                              , Just b /= rrBackend, b `notElem` map fst compiled ]
    pure (compiled ++ rendered)

-- | The backends a viewer can be drawn with (the platform's).
viewerBackends :: Viewer -> [BackendId]
viewerBackends Viewer{..} = case vCodeWithArgs of
  CodeWithArgs _ _ (ViewerChain chain) -> map fst chain

-- | Render with the first of a renderer's backends that accepts the
-- viewer and the view, and doesn't give up on the render (the render
-- function says it did: then the next one renders from scratch). The
-- render function is given the report for its backend (it's drawing
-- it). Left, with why, if none of them would.
runRenderer :: Renderer -> ViewGeometry
            -> (RenderReport -> BlockFunction -> IO (Either Decline r))
            -> IO (Either RenderReport r)
runRenderer (Renderer tries) geometry render = go [] tries
  where
    go declined = \case
      [] -> pure (Left (RenderReport Nothing (reverse declined)))
      (b, getBlocks) : rest -> getBlocks >>= \case
        Left why -> go ((b, why) : declined) rest
        Right bf -> case bfView bf geometry of
          Just why -> go ((b, why) : declined) rest
          Nothing -> render (RenderReport (Just b) (reverse declined)) bf >>= \case
            Left why -> go ((b, why) : declined) rest
            Right r -> pure (Right r)

-- | Problems a viewer's script ran into while rendering. A pixel that hit
-- one of them is drawn magenta.
data ViewerIssues = ViewerIssues
  { viOutOfMemory :: Bool  -- ^ some pixel's lists or text didn't fit in
                           --   its scratch memory
  , viBadIndex    :: Bool  -- ^ some pixel indexed a list out of range
  } deriving (Eq, Show)

instance Semigroup ViewerIssues where
  ViewerIssues a b <> ViewerIssues c d = ViewerIssues (a || c) (b || d)

instance Monoid ViewerIssues where
  mempty = ViewerIssues False False

-- | A message for the user explaining a render's issues, if there were any.
describeViewerIssues :: ViewerIssues -> Maybe String
describeViewerIssues ViewerIssues{..}
  | null problems = Nothing
  | otherwise = Just ("Magenta pixels: the script " ++ intercalate ", and " problems ++ ".")
  where
    problems =
      [ "ran out of scratch memory for its lists or text" | viOutOfMemory ]
      ++ [ "indexed a list or table out of range" | viBadIndex ]

-- | 'describeViewerIssues', for a render a backend drew: on the GPU, whose
-- scratch memory is much smaller than the CPU's, it says so.
describeRenderIssues :: RenderReport -> ViewerIssues -> Maybe String
describeRenderIssues RenderReport{..} issues = describeViewerIssues issues <&> \message ->
  case rrBackend of
    Just b | b /= Cpu, viOutOfMemory issues ->
      message ++ " (On the GPU, a pixel's lists have 4 KB; on the CPU, 1 MB: "
              ++ "\"Draw with\" CPU, in the viewer's menu.)"
    _ -> message

assertMissingViewerArgs :: forall env t
                         . EnvironmentProxy env
                        -> (MissingViewerArgs env => t)
                        -> Maybe t
assertMissingViewerArgs env ok = do
  let assertAbsent :: forall name -> KnownSymbol name => Maybe (AssertAbsent name env)
      assertAbsent name = case lookupEnv' (Proxy @name) env of
        Absent' pf -> recallIsAbsent pf (Just AssertAbsent)
        _          -> Nothing

  AssertAbsent <- assertAbsent InternalX
  AssertAbsent <- assertAbsent InternalY
  AssertAbsent <- assertAbsent InternalDX
  AssertAbsent <- assertAbsent InternalDY
  AssertAbsent <- assertAbsent "color"
  pure ok

data AssertAbsent name env where
  AssertAbsent :: forall name env. NotPresent name env => AssertAbsent name env


-- | Compiles a viewer's code, given the project's autocolor lookup (for
-- @autocolor@ and @get_autocolor@; see "Actor.Autocolor"), to what
-- renders its blocks, or declines to (with why: GPU_PLAN.md,
-- "Declining"), for the next backend to try. What it compiles to is good
-- for as long as the backend is (rendering goes on long after the
-- compile), and a compile can be done on any thread.
newtype ViewerCompiler = ViewerCompiler
  { compileViewer :: forall env
                   . (MissingViewerArgs env, KnownEnvironment env)
                  => AutocolorLookup
                  -> Code (ViewerEnv env)
                  -> IO (Either Decline (CompiledViewer env)) }

-- | Resolve a viewer's already-parsed body code ('ParsedCode', the untyped
-- statement syntax 'Language.Code.Parser.parseParsedCode' produces) against
-- a specific 'ViewerContext', typechecking it there. Takes a
-- 'ParsedCode' rather than a raw source string so that a caller which
-- already has one in hand (e.g. the unified-script builder, which parsed
-- the whole project file in a single Earley pass) never needs to
-- re-serialize and re-tokenize it -- the normal, string-sourced YAML path
-- (see 'Actor.Viewer.Complex.ComplexViewer') just parses its @code:@
-- string into a 'ParsedCode' once and passes that in here, same as
-- before.
parseViewerScript :: forall env
                   . Bool
                  -> Maybe String
                  -> ViewerContext env
                  -> ParsedCode
                  -> Either (SourceRange, String) (Code (ViewerEnv env))
parseViewerScript expanded mpx ViewerContext{..} c = do
  let env = contextToEnv vcContext
  withEnvironment env $ do

    let declareE :: forall n -> forall t e. KnownSymbol n => TypeProxy t -> EnvironmentProxy e
                 -> Either (SourceRange, String) (EnvironmentProxy ( '(n,t) ': e ))
        declareE n t e = case lookupEnv' (Proxy @n) e of
          Found'{} -> throwError (NoSourceRange, "Internal error: duplicate definition of `" ++
                                   symbolVal (Proxy @n) ++ "`.")
          Absent' pf -> pure (recallIsAbsent pf $ declare t e)

    -- Bind all of the internal bookkeeping variables
    env' :: EnvironmentProxy (InternalViewerEnv env) <-
      (     declareE InternalIterations      IntegerType
        <=< declareE InternalStuck           BooleanType
        <=< declareE InternalIterationLimit  IntegerType
        <=< declareE InternalEscapeRadius    RealType
        <=< declareE InternalVanishingRadius RealType
        <=< declareE InternalX               RealType
        <=< declareE InternalY               RealType
        <=< declareE InternalDX              RealType
        <=< declareE InternalDY              RealType
        <=< declareE "color"                 ColorType
      ) env

    withEnvironment env' $ do

      let getVar :: forall n -> forall t e.  KnownSymbol n
                 => TypeProxy t -> EnvironmentProxy e -> Either (SourceRange, String) (Value '(e, t))
          getVar n t e = withEnvironment e $ case lookupEnv (Proxy @n) t e of
            Found pf -> pure (Var (Proxy @n) t pf)
            _ -> throwError (NoSourceRange,
                             "INTERNAL ERROR, there was a problem locating `" ++ symbolVal (Proxy @n) ++ "`")

      let i = Const (Scalar ComplexType (0 :+ 1))
          -- (only a sphere viewer is given whether it's showing the sphere)
          onSphere = sphereViewName `Map.member` envToMap env
          internal :: forall n -> KnownSymbol n => RealIn
          internal n = RealIn (getVar n RealType)

      -- Bind the pixel size (and a real viewer's pixel width and
      -- height) around the body; each must be a new name.
      let pixelVars = (fromMaybe "[unused] pixel size" mpx, internal InternalDX) : case vcCoord of
            ComplexCoordinate _ -> []
            RealCoordinates _ _ -> [ (pixelWidthVar, internal InternalDX)
                                   , (pixelHeightVar, internal InternalDY) ]
          -- (a complex viewer given its view can show the sphere, see
          -- "Actor.Viewer.Sphere"; or the hyperbolic disk, see
          -- "Actor.Viewer.Disk")
          c' = case vcCoord of
            ComplexCoordinate z | hyperbolicViewName `Map.member` envToMap env
                                  -> let px = fromMaybe "[unused] pixel size" mpx
                                         -- (with a group, folded into its polygon)
                                         grouped = groupMarkerName `Map.member` envToMap env
                                     in inTheHyperbolicPlane z px (if grouped then Just (groupFoldCode z px) else Nothing) c
                                | onSphere -> onTheSphere z mpx (not (z `Map.member` envToMap env)) expanded c
            _ -> c
          body :: forall e. KnownEnvironment e => EnvironmentProxy e -> Either (SourceRange, String) (Code e)
          body e = bindFreshReals pixelVars e $ \e' ->
            left (errorLocation &&& unlines . pp) ((if expanded then runExpandedCodeFor else runParsedCodeFor) viewerResults e' c')

      -- Bind the viewer's coordinate(s) to the point: a variable that's
      -- already defined (a configuration value) is set, and must have
      -- the right type; otherwise, it's a new variable.
      code :: Code (InternalViewerEnv env) <- case vcCoord of
        -- (on the sphere, the point is a point of Ĉ, which the code
        -- itself declares, or sets: see 'onTheSphere')
        ComplexCoordinate z | onSphere -> case Map.lookup z (envToMap env) of
          Just (SomeType t) | Just Refl <- sameHaskellType t (Pair2Type ComplexType ComplexType)
                            , surfaceTypeMarker z ExtComplexT `Map.member` envToMap env -> body env'
                            | otherwise -> throwError (NoSourceRange,
                                "A sphere viewer's variable is a point of the Riemann sphere, so `" ++ z
                                ++ "` should be one too: declare it `" ++ z ++ " : Ĉ`.")
          Nothing -> body env'
        ComplexCoordinate z -> case someSymbolVal z of
          SomeSymbol zp -> do
            x <- getVar InternalX RealType env'
            y <- getVar InternalY RealType env'
            bindOrDeclare zp ComplexType (R2C x + i * R2C y) env' body
        RealCoordinates xn yn -> case (someSymbolVal xn, someSymbolVal yn) of
          (SomeSymbol xp, SomeSymbol yp) -> do
            x <- getVar InternalX RealType env'
            bindOrDeclare xp RealType x env' $ \e1 -> do
              y <- getVar InternalY RealType e1
              bindOrDeclare yp RealType y e1 body

      -- (a viewer can only read tables; see 'Language.Code.TableWrite')
      when (writesTables code) $ throwError (NoSourceRange,
        "Only a tool can reset a table or write to one: a viewer can only read tables.")

      -- Now bind all of the bookkeeping variables (the iteration count
      -- and whether a loop got stuck starting from where the hoisted part
      -- of the code left them, if it has loops: see 'hoistViewerCode')
      let (_, code') = (env', code)
                     & letInEnv (hoistedOr hoistedIterations IntegerType 0)
                     & letInEnv (hoistedOr hoistedStuck BooleanType False)
                     & letInEnv (fromMaybe (Const (Scalar typeProxy 100)) vcIterLimit)
                     & letInEnv (fromMaybe (Const (Scalar typeProxy 10.0)) vcEscapes)
                     & letInEnv (fromMaybe (Const (Scalar typeProxy 0.0001)) vcVanishes)

      pure code'

-- | The value of a variable, if the environment has one by that name and
-- type, or else a constant.
hoistedOr :: forall e t. KnownEnvironment e => String -> TypeProxy t -> HaskellType t -> Value '(e, t)
hoistedOr name ty dflt = case someSymbolVal name of
  SomeSymbol n -> case lookupEnv n ty (envProxy (Proxy @e)) of
    Found pf -> Var n ty pf
    _ -> Const (Scalar ty dflt)

-- | What comes of a viewer's code, for each pixel: all the rest of it
-- is there only to work this out (see "Language.Code.DeadCode"). A
-- colorizer's code is part of the viewer's by now.
viewerResults :: Set String
viewerResults = Set.singleton "color"

-- | Split a viewer's code (see "Language.Code.Hoist") into the part that's
-- the same for every pixel and the rest, given its pixel size variable,
-- its coordinate, and the environment of its configuration (and view).
-- 'Nothing' when there's nothing worth running once, or the code doesn't
-- check (which building it as it is will report).
hoistViewerCode :: Maybe String -> Coordinate -> EnvironmentProxy env -> ParsedCode -> Maybe Split
hoistViewerCode mpx coord env code =
  -- (Each part leaves out the code its results don't need, when it's
  -- checked: see "Language.Code.DeadCode". That isn't done here, before
  -- the split, since then code that's left out wouldn't be checked at
  -- all.)
  either (const Nothing) (splitHoistable varying) (expandParsedCode tenv code)
  where
    -- (a sphere viewer's point is a point of Ĉ)
    coordinates = case coord of
      ComplexCoordinate z | sphereViewName `Map.member` envToMap env -> [(z, ExtComplexT)]
      ComplexCoordinate z -> [(z, ComplexT)]
      RealCoordinates x y -> [(x, RealT), (y, RealT)]
    pixelSizes = fromMaybe "[unused] pixel size" mpx : case coord of
      ComplexCoordinate _ -> []
      RealCoordinates _ _ -> [pixelWidthVar, pixelHeightVar]
    pixelInternals = [ symbolVal (Proxy @InternalX), symbolVal (Proxy @InternalY)
                     , symbolVal (Proxy @InternalDX), symbolVal (Proxy @InternalDY) ]
    -- (a grouped viewer's code is also given where its point is in the
    -- group's polygon: see "Actor.Viewer.Group")
    grouped = groupMarkerName `Map.member` envToMap env
    groupVars = if grouped then groupVariables else []
    varying = Set.fromList ("color" : map fst coordinates ++ pixelSizes ++ pixelInternals ++ map fst groupVars)
    -- (the types of the names the viewer's code sees, as 'parseViewerScript'
    -- binds them)
    tenv = strictTypeEnv $ markSphere $ Map.unions
      [ Map.map (\(SomeType t) -> typeToFS t) (envToMap env)
      , Map.fromList coordinates
      , Map.fromList groupVars
      , Map.fromList [ (n, RealT) | n <- pixelSizes ++ pixelInternals ]
      , Map.fromList [ ("color", ColorT), (internalIterations, IntegerT), (internalStuck, BooleanT)
                     , (internalIterationLimit, IntegerT), (internalEscapeRadius, RealT)
                     , (internalVanishingRadius, RealT) ] ]

-- | A viewer function that first runs the part of a viewer's code that's
-- the same for every pixel (compiled, or interpreted, by the given
-- 'ToolExec'), once each time it's given the configuration's values,
-- and then renders with the given function, with those values as that
-- part left them. If that part fails (an index out of range, say), every
-- pixel is magenta, as it would have been had each pixel run it.
hoistedViewerFunction :: ToolExec -> EnvironmentProxy env -> Code env -> CompiledViewer env
                      -> IO (CompiledViewer env)
hoistedViewerFunction exec env prefix (CompiledViewer bind) = do
  invoke <- exec env prefix
  pure $ CompiledViewer $ \args -> do
    refs <- mapContextM @HaskellValue @IORefTypeOfBinding (\_ _ -> newIORef) args
    let eargs = mapContext @IORefTypeOfBinding @EventArgument_
                  (\_ _ r -> EventArgument (Just <$> readIORef r) (Just (\_ v -> writeIORef r v))) refs
    flag <- newCancelFlag
    try (startHandlerRun (invoke eargs) flag >>= id) >>= \case
      Right () -> mapContextM @IORefTypeOfBinding @HaskellValue (\_ _ -> readIORef) refs >>= bind
      Left (err :: SomeException) -> do
        let magenta ViewerArgs{..} = do
              let (w, h) = (fromIntegral vaWidth, fromIntegral vaHeight) :: (Int, Int)
              forM_ [0 .. w * h - 1] $ \k -> do
                pokeElemOff vaBuffer (3 * k + 0) 0xff
                pokeElemOff vaBuffer (3 * k + 1) 0x00
                pokeElemOff vaBuffer (3 * k + 2) 0xff
              let memory = "memory" `isInfixOf` show err
              pure (Right ViewerIssues { viOutOfMemory = memory, viBadIndex = not memory })
        pure BlockFunction { bfView = const Nothing, bfBlock = magenta, bfCoarse = True, bfPace = Nothing }

cloneViewer :: Viewer -> IO Viewer
cloneViewer v = do
  newTitle     <- newVariable =<< getDynamic (vTitle v)
  newSize      <- newVariable =<< getDynamic (vSize v)
  newPosition  <- newVariable =<< getDynamic (vPosition v)
  newCenter    <- newVariable =<< getDynamic (vCenter v)
  newPixelSize <- newVariable =<< getDynamic (vPixelSize v)
  newAspect    <- newVariable =<< getDynamic (vAspect v)
  newView      <- newVariable =<< getDynamic (vView v)
  newGlobe     <- newVariable =<< getDynamic (vGlobe v)
  newIsometry  <- newVariable =<< getDynamic (vIsometry v)
  newOverride  <- newVariable =<< getDynamic (vBackendOverride v)
  pure $ Viewer
    { vTitle = newTitle
    , vSize  = newSize
    , vPosition = newPosition
    , vCanResize = vCanResize v
    , vVisible = vVisible v
    , vCenter = newCenter
    , vPixelSize = newPixelSize
    , vAspect = newAspect
    , vOriginalCenter = vOriginalCenter v
    , vOriginalPixelSize = vOriginalPixelSize v
    , vOriginalAspect = vOriginalAspect v
    , vCoordinate = vCoordinate v
    , vView = newView
    , vGlobe = newGlobe
    , vIsometry = newIsometry
    , vOriginalView = vOriginalView v
    , vOriginalGlobe = vOriginalGlobe v
    , vOriginalIsometry = vOriginalIsometry v
    , vOriginalHyperbolicPixelSizes = vOriginalHyperbolicPixelSizes v
    , vGroup = vGroup v
    , vLattice = vLattice v
    , vTiled = vTiled v
    , vOriginalTiled = vOriginalTiled v
    , vOriginalPlaneView = vOriginalPlaneView v
    , vSaveView = vSaveView v

    , vListen = vListen v
    , vTools = vTools v
    , vSelectTool = vSelectTool v
    , vRefreshOverlay = vRefreshOverlay v
    , vStopOverlay = vStopOverlay v
    , vListenOverlay = vListenOverlay v
    , vOverlayButtons = vOverlayButtons v
    , vOverlayTimers = vOverlayTimers v
    , vOverlayHandler = vOverlayHandler v
    , vCodeWithArgs = vCodeWithArgs v
    , vBackendOverride = newOverride
    , vDrawCmds = vDrawCmds v
    , vDrawCmdsChanged = vDrawCmdsChanged v
    , vBuildToolHandler = vBuildToolHandler v
    }

-- | Refresh a viewer's overlay for its current view (see 'vRefreshOverlay').
refreshOverlay :: Viewer -> IO ()
refreshOverlay v = newCancelFlag >>= \flag -> refreshOverlayWith flag v

-- | 'refreshOverlay', stopped (with no effect) when the flag is set.
refreshOverlayWith :: CancelFlag -> Viewer -> IO ()
refreshOverlayWith flag v = do
  px <- getDynamic (vPixelSize v)
  aspect <- getDynamic (vAspect v)
  vRefreshOverlay v flag (px, px * aspect)

-- | A fallback viewer function that paints every point grey
allGrey :: ViewerFunction '[]
allGrey = ViewerFunction $ \_ -> pure $ \ViewerArgs{..} -> do
  let (w, h) = (fromIntegral vaWidth, fromIntegral vaHeight)
  forM_ [0..w - 1] $ \j ->
    forM_ [0..h - 1] $ \i -> do
      pokeElemOff vaBuffer (3 * j * w + 3 * i + 0) 0x7f
      pokeElemOff vaBuffer (3 * j * w + 3 * i + 1) 0x7f
      pokeElemOff vaBuffer (3 * j * w + 3 * i + 2) 0x7f
  pure mempty

defaultIterLimit, defaultMaxRadius, defaultMinRadius :: ParsedValue
defaultIterLimit = fromRight (error "INTERNAL ERROR: defaultIterLimit") $ parseParsedValue "100"
defaultMaxRadius = fromRight (error "INTERNAL ERROR: defaultMaxRadius") $ parseParsedValue "10"
defaultMinRadius = fromRight (error "INTERNAL ERROR: defaultMinRadius") $ parseParsedValue "0.0001"

------------------------------------------------------------------------
-- Backend
------------------------------------------------------------------------

-- | A factory that sets up the draw-command accumulation system for a viewer's
-- tools.  Returns three things:
--   * an action to read all accumulated draw commands (grouped by layer),
--   * an action to check whether any commands have been added since last read,
--   * a function from layer number to a 'DrawSink' for that layer.
newtype ToolRunnerFactory = ToolRunnerFactory
  { makeToolRunnerForLayer :: IO ( IO [[DrawCommand]]
                                 , IO Bool
                                 , Int -> DrawSink
                                 )
  }

-- | Everything a frontend draws and runs with: the backends it was built
-- with, put together by 'withBackends' (a frontend's own @Backends@
-- module chooses them, by its cabal flags).
data Backend = Backend
  { bViewerCompilers   :: [(BackendId, ViewerCompiler)]
    -- ^ The backends this platform has, to compile viewers with (each
    --   viewer is drawn with the first of them in its order that will
    --   draw it: see 'Renderer').
  , bToolRunnerFactory :: ToolRunnerFactory
  , bToolRunner        :: ToolRunner
    -- ^ How tool event handlers are executed: 'defaultToolRunner' (interpreter)
    --   or a backend-specific JIT-compiled runner.
  , bRunOnce           :: AutocolorLookup -> ToolExec
    -- ^ How code that runs once and gives back its variables is run: the
    --   part of a viewer's code that's the same for every pixel (see
    --   'hoistedViewerFunction'). Like a tool's handler, but drawing
    --   nothing.
  }

-- | A CPU backend (LLVM, the interpreter, WebAssembly): a frontend is
-- built with exactly one, which runs tools and the code that runs once a
-- render, and draws viewers on the CPU. It's started for as long as an
-- action runs, giving a 'Backend' whose only viewer compiler is its own.
newtype CpuBackend = CpuBackend
  { withCpuBackend :: forall a. (Backend -> IO a) -> IO a }

-- | Backends that only draw viewers (the GPU's), alongside the CPU
-- backend: their viewer compilers, made when the frontend starts (they
-- should leave starting anything costly, a GPU, until they first compile
-- a viewer).
newtype ViewerBackends = ViewerBackends
  { startViewerBackends :: IO [(BackendId, ViewerCompiler)] }

-- | A frontend's backends, put together: the CPU backend's viewer
-- compiler, then the others', in the order given (the order a viewer
-- tries them in is the app's, not this: see 'Renderer').
withBackends :: CpuBackend -> [ViewerBackends] -> (Backend -> IO a) -> IO a
withBackends cpu others action = withCpuBackend cpu $ \backend -> do
  more <- concat <$> mapM startViewerBackends others
  action backend { bViewerCompilers = bViewerCompilers backend ++ more }

-- | The default 'ToolRunnerFactory': tool scripts are executed by the
-- pure Haskell interpreter, and draw commands are accumulated in an
-- in-memory layer map for the UI to paint afterward.
defaultToolRunnerFactory :: ToolRunnerFactory
defaultToolRunnerFactory = ToolRunnerFactory $ do
  layersMVar <- newMVar (Map.empty :: Map Int [DrawCommand])
  dcChanged  <- newMVar False

  let consDrawCmd :: DrawCommand
                  -> Maybe [DrawCommand]
                  -> Maybe [DrawCommand]
      consDrawCmd = \case
        Clear{} -> const (Just [])
        c       -> Just . \case
          Nothing -> [c]
          Just cs -> c : cs

      emit :: Int -> DrawCommand -> IO ()
      emit n cmd' = do
        -- (in this order: whoever takes the drawings in between hasn't
        -- this one, but will be told they've changed)
        modifyMVar_ layersMVar (pure . Map.alter (consDrawCmd cmd') n)
        modifyMVar_ dcChanged  (pure . const True)

      mkSink :: Int -> DrawSink
      mkSink n = DrawSink
        { dsClear  = emit n (Clear EmptyEnvProxy)
        , dsStroke = \c -> emit n (SetStroke EmptyEnvProxy c)
        , dsFill   = \c -> emit n (SetFill EmptyEnvProxy c)
        , dsPoint  = \p -> emit n (DrawPoint EmptyEnvProxy p)
        , dsLine   = \f t -> emit n (DrawLine EmptyEnvProxy f t)
        , dsCircle = \fill u r p -> emit n (DrawCircle EmptyEnvProxy fill u r p)
        , dsRect   = \fill f t -> emit n (DrawRect EmptyEnvProxy fill f t)
        , dsWrite  = \txt pt -> emit n (Write EmptyEnvProxy txt pt)
        }

      getDrawCommands = do
        tryTakeMVar dcChanged >>= \case
          Nothing -> pure ()
          Just _  -> putMVar dcChanged False
        tryReadMVar layersMVar >>= \case
          Nothing -> pure [[]]
          Just m  -> pure (map reverse (Map.elems m))

      drawCommandsChanged = tryReadMVar dcChanged >>= \case
        Nothing -> pure True
        Just tf -> pure tf

  pure (getDrawCommands, drawCommandsChanged, mkSink)
