{-# language OverloadedStrings, RequiredTypeArguments #-}
module Actor.Viewer.Complex
  ( ComplexViewer(..)
--  , listenForChanges
  ) where

import FractalStream.Prelude ()

import Actor.Viewer
import Actor.Layout
import Actor.Tool
import Actor.Event (Coordinate(..), ViewKind(..))
import Actor.Viewer.Sphere (Globe)
import Actor.Viewer.Disk (Isometry)
import Actor.Viewer.Group (FoldData)
import Actor.Viewer.Lattice (Lattice)

import Data.DynamicValue

import Language.Value.Parser
import Language.Parser.SourceRange

data ComplexViewer = ComplexViewer
  { cvTitle :: Parsed String
  , cvSize :: Variable Dimensions
  , cvPosition :: Variable Dimensions
  , cvCanResize :: Variable Bool
  , cvCenter :: (Double, Double)
  , cvPixelSize :: Double
  , cvAspect :: Double
    -- ^ The height of a pixel over its width (always 1 for a complex viewer).
  , cvCoord :: Coordinate
  , cvView :: ViewKind
    -- ^ How the viewer starts out showing its points (@view=@).
  , cvViewV :: Variable ViewKind
  , cvTiledV :: Maybe (Variable Bool)
  , cvOriginalTiled :: Maybe Bool
    -- ^ With a lattice or a group, whether it shows all of its tiles
    -- (or only its fundamental domain).
    -- ^ How it shows them now: a complex viewer can switch between the
    -- plane and the sphere.
  , cvGlobeV :: Variable Globe
    -- ^ The globe's orientation, when it shows the sphere.
  , cvIsometryV :: Variable Isometry
    -- ^ The view of the hyperbolic plane, when it shows the disk.
  , cvCenterV :: Variable (Double, Double)
    -- ^ The current view's center (the 'Actor.Viewer.vCenter' of the
    -- viewer built from this), which its code and tools can read.
  , cvOriginalGlobe :: Globe
  , cvOriginalIsometry :: Isometry
  , cvHyperbolicPixelSizes :: (Double, Double)
    -- ^ The pixel sizes its displays of the hyperbolic plane start with:
    -- the disk's (in units of its radius), and the half-plane's.
  , cvPixel :: Mapped (Maybe String) (Either String (Maybe String))
  , cvEscapeRadius :: Parsed (Maybe ParsedValue)
  , cvVanishRadius :: Parsed (Maybe ParsedValue)
  , cvIterationLimit :: Parsed (Maybe ParsedValue)
  , cvCode :: Mapped CodeString (Either (SourceRange, String) SomeViewerWithContext)
  , cvTools :: Variable [Tool]
  , cvGroup :: Maybe (Dynamic FoldData)
    -- ^ Its group (@modulo the group@), ready to fold with, if it has one.
  , cvGroupProblem :: Dynamic (Maybe String)
    -- ^ What's wrong with its group's table, if anything (the viewer is
    -- paused, saying so, until it's put right).
  , cvLattice :: Maybe (Dynamic (Maybe Lattice))
    -- ^ Its lattice (`modulo the lattice`), as the configuration's values give it
    -- (nothing, while they don't), if it has one.
  , cvVisible :: Dynamic Bool
    -- ^ Whether it's shown: its @show if:@, over the configuration, or
    -- always, without one.
  , cvOverlay :: Maybe Tool
    -- ^ Its overlay (@\@overlay@), if it has one: built like a tool,
    -- but never offered for selection (see 'Actor.Viewer.vRefreshOverlay').
  , cvOverlayTimers :: [(String, Int)]
    -- ^ Its overlay's timers, by name, with their intervals in ms.
  , cvOverlayButtons :: [(String, String)]
    -- ^ Its overlay's buttons, in order, with their shortcut keys (@""@
    -- for none).
  }

