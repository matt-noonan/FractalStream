{-# LANGUAGE OverloadedStrings #-}
{- |
Module       : Drawing
Description  : A viewer's drawings, as the page draws them

What a viewer's tools and overlay have drawn (its layers of draw
commands), as JSON for the page, which draws them over the picture with
Canvas2D (@web/src/drawing.ts@), as "Actor.Viewer.Overlay" draws them for
fsrun's captures: each layer starts with white for the pen and the fill.

The page places a shape by its screen-plane coordinates: on the plane,
those are the model's own; on the sphere (where a viewer's center is the
globe's), they're in units of its radius, so a shape is projected here,
as the overlay does it ('lineOnScreen', 'circleOnScreen': points sampled
along it), into the runs of it that are visible. A drawing's points are
homogeneous (see 'Language.Draw.DrawSink').

Shapes:

> { "k": "point", "p": [x, y], "s": stroke }
> { "k": "line", "a": [x, y], "b": [x, y], "s": stroke }
> { "k": "circle", "c": [x, y], "r": radius (in model units), "f": fill or null, "s": stroke }
> { "k": "rect", "a": [x, y], "b": [x, y], "f": fill or null, "s": stroke }
> { "k": "text", "p": [x, y], "t": text, "s": stroke }
> { "k": "runs", "at": place, "n": runs, "s": stroke }        (the sphere)
> { "k": "polygon", "at": place, "f": fill, "s": stroke }     (the sphere)

with colors as #rrggbb. The last two's points aren't in the JSON, which
takes much longer to make of them than working them out does, but all
together in a list of numbers, where each run (or a polygon's outline) is
its number of points, then each one's x and y: a shape's are from its place
there. Lines drawn one after another, in one color, are one shape's runs. A shape at a point that isn't finite is left out
(as the overlay skips it).
-}
module Drawing
  ( drawingData
  ) where

import Actor.Viewer.Sphere (Projection(..), HPoint, homPlane, homToScreen, lineOnScreen, circleOnScreen, flatShift)
import Data.Color (Color, colorToRGB, white)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Language.Draw

import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import Text.Printf (printf)

-- | A viewer's drawings, one list per layer: drawn with each projection
-- (a grouped viewer's are repeated in each tile on the screen: see
-- 'Actor.Viewer.overlayProjections'). As JSON, and the numbers it refers to.
drawingData :: [Projection] -> [[DrawCommand]] -> (Aeson.Value, [Double])
drawingData projs layers = (Aeson.toJSON (map (map fst) placed), concat [ ns | l <- placed, (_, ns) <- l ])
  where
    (_, placed) = mapAccumL (mapAccumL place) (0 :: Int)
                    [ joinLines (concat [ drawingLayer p l | p <- projs ]) | l <- layers ]
    place at = \case
      Plain v -> (at, (v, []))
      Runs _ stroke rs ->
        let ns = concatMap runNumbers rs
        in (at + length ns, (Aeson.object [ "k" .= ("runs" :: Text.Text), "at" .= at, "n" .= length rs, "s" .= stroke ], ns))
      Polygon fill stroke r ->
        let ns = runNumbers r
        in (at + length ns, (Aeson.object [ "k" .= ("polygon" :: Text.Text), "at" .= at, "f" .= fill, "s" .= stroke ], ns))
    runNumbers r = fromIntegral (length r) : concat [ [x, y] | (x, y) <- r ]

-- | A shape: as JSON; or runs of points (whether they're of lines), or a
-- polygon, whose points go apart.
data DrawnShape
  = Plain Aeson.Value
  | Runs Bool Text.Text [[(Double, Double)]]
  | Polygon Text.Text Text.Text [(Double, Double)]

-- | Lines drawn one after another, in one color, as one shape.
joinLines :: [DrawnShape] -> [DrawnShape]
joinLines = \case
  Runs True stroke rs : rest ->
    let (more, others) = lines' rest
        lines' = \case
          Runs True s rs' : xs | s == stroke -> let (m, o) = lines' xs in (rs' : m, o)
          xs -> ([], xs)
    in Runs True stroke (concat (rs : more)) : joinLines others
  x : rest -> x : joinLines rest
  [] -> []

drawingLayer :: Projection -> [DrawCommand] -> [DrawnShape]
drawingLayer proj = layer (hex white) (hex white)
  where
    -- (the colors as JSON has them: worked out once each, not for each shape)
    layer :: Text.Text -> Text.Text -> [DrawCommand] -> [DrawnShape]
    layer _ _ [] = []
    layer stroke fill (cmd : cmds) = case cmd of
      SetStroke _ c -> layer (hex c) fill cmds
      SetFill _ c -> layer stroke (hex c) cmds
      Clear _ -> layer stroke fill cmds
      _ -> shape stroke fill cmd ++ layer stroke fill cmds

    shape :: Text.Text -> Text.Text -> DrawCommand -> [DrawnShape]
    shape stroke fill = \case
      DrawPoint _ p -> [ obj "point" [ "p" .= q, "s" .= stroke ] | Just q <- [at p] ]
      -- (the viewer's geodesic: see 'lineOnScreen')
      DrawLine _ a b -> case proj of
        _ | Just _ <- flatShift proj -> [ obj "line" [ "a" .= plane a, "b" .= plane b, "s" .= stroke ]
                          | finite (plane a), finite (plane b) ]
        _ -> runs True stroke (lineOnScreen proj a b)
      -- (a marker: a circle on the screen, its radius in pixels)
      DrawCircle _ filled ScreenPixels r c ->
        [ obj "marker" [ "c" .= q, "px" .= r, "f" .= fillOf filled, "s" .= stroke ] | Just q <- [at c], finite (r, r) ]
      -- (its radius in the viewer's own metric: see 'circleOnScreen')
      DrawCircle _ filled ModelUnits r c -> case proj of
        _ | Just _ <- flatShift proj ->
          [ obj "circle" [ "c" .= plane c, "r" .= r, "f" .= fillOf filled, "s" .= stroke ]
          | finite (plane c), finite (r, r) ]
        _ -> case circleOnScreen proj c r of
          (rs, True) | filled, [run] <- clean rs ->
            [ Polygon fill stroke run ]
          (rs, _) -> runs False stroke rs
      -- (only on the plane: a sphere's or a hyperbolic plane's tool can't
      -- draw rectangles)
      DrawRect _ filled a b -> case proj of
        _ | Just _ <- flatShift proj ->
          [ obj "rect" [ "a" .= plane a, "b" .= plane b, "f" .= fillOf filled, "s" .= stroke ]
          | finite (plane a), finite (plane b) ]
        _ -> []
      Write _ t p -> [ obj "text" [ "p" .= q, "t" .= t, "s" .= stroke ] | Just q <- [at p] ]
      _ -> []
      where
        fillOf filled = if filled then Just (fill) else Nothing
        -- (a point of the plane, moved by the copy's lattice translation,
        -- for a lattice viewer's copies in other tiles)
        plane p = let (x, y) = homPlane p
                      (dx, dy) = fromMaybe (0, 0) (flatShift proj)
                  in (x + dx, y + dy)

    -- where a point is on the screen plane (nowhere, behind the globe)
    at :: HPoint -> Maybe (Double, Double)
    at p = case homToScreen proj p of
      Just q | finite q -> Just q
      _ -> Nothing

    clean = filter (\r -> length r >= 2) . map (filter finite)

    runs ofLines stroke rs = case clean rs of
      [] -> []
      rs' -> [ Runs ofLines stroke rs' ]

    obj :: Text.Text -> [(Aeson.Key, Aeson.Value)] -> DrawnShape
    obj k fields = Plain $ Aeson.object (("k" .= k) : fields)

finite :: (Double, Double) -> Bool
finite (x, y) = not (isNaN x || isInfinite x || isNaN y || isInfinite y)

hex :: Color -> Text.Text
hex c = let (r, g, b) = colorToRGB c in Text.pack $ printf "#%02x%02x%02x" r g b
