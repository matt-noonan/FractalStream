{-# language QuasiQuotes #-}
module ScenarioSpec (spec) where

import Test.Hspec

import FractalStream.Prelude

import Language.Type
import Language.Environment
import Language.Value
import Language.Value.Typecheck (ParsedValue, atType)
import Language.Value.Evaluator (evaluate)
import Language.Typecheck (TC(..), TCError)

import Scenario
import Actor.Movie (InsetCorner(..))
import Actor.Event (Coordinate(..), ViewKind(..))

import Text.RawString.QQ

-- | Resolve a closed (variable-free) value expression to a concrete
-- Double, for asserting on what the parser produced. Scenario-language
-- numeric literals never reference project variables (that's what
-- "set parameter"'s own value is for), so every 'ParsedValue' a command
-- carries ought to type-check against the empty environment.
resolveReal :: ParsedValue -> Either String Double
resolveReal pv = case (atType pv RealType :: TC (Value '( '[], 'RealT))) of
  TC (Left e)  -> Left (ppErr e)
  TC (Right v) -> Right (evaluate v EmptyContext)

resolveComplex :: ParsedValue -> Either String (Complex Double)
resolveComplex pv = case (atType pv ComplexType :: TC (Value '( '[], 'ComplexT))) of
  TC (Left e)  -> Left (ppErr e)
  TC (Right v) -> Right (evaluate v EmptyContext)

ppErr :: TCError -> String
ppErr = unlines . pp

shouldResolveTo :: ParsedValue -> Double -> Expectation
shouldResolveTo pv expected = case resolveReal pv of
  Left err -> expectationFailure ("expected " ++ show expected ++ ", got error: " ++ err)
  Right x  -> x `shouldBe` expected

onlyCommand :: String -> (Command -> Expectation) -> Expectation
onlyCommand src check = case parseScenario src of
  Left (_, err)  -> expectationFailure ("parse failed: " ++ err)
  Right [cmd]    -> check cmd
  Right cmds     -> expectationFailure ("expected exactly one command, got " ++ show (length cmds))

shouldFailToParse :: String -> Expectation
shouldFailToParse src = case parseScenario src of
  Left _  -> pure ()
  Right _ -> expectationFailure "expected a parse error, but it succeeded"

spec :: Spec
spec = parseSpec >> overridesSpec

-- | The output paths of the file-writing commands, in order.
outputPaths :: [Command] -> [FilePath]
outputPaths = mapMaybe $ \case
  CaptureViewer _ p     -> Just p
  CaptureViewerBase _ p -> Just p
  RecordMovie _ p _ _   -> Just p
  _ -> Nothing

overridesSpec :: Spec
overridesSpec = describe "applyOverrides" $ do
  let parsed src = either (error . snd) id (parseScenario src)
      oneOfEach = parsed [r|select viewer "V"
capture viewer "V" to "a.png"
record viewer "V" to "m.mov" frames 2 fps 1 using "t = t"
|]
      twoCaptures = parsed [r|capture viewer "V" to "a.png"
capture viewer "V" base to "b.png"
|]

  it "leaves the commands alone with no overrides" $
    fmap outputPaths (applyOverrides noOverrides twoCaptures) `shouldBe` Right ["a.png", "b.png"]

  it "replaces the one capture's and the one recording's paths" $
    fmap outputPaths (applyOverrides (Overrides (Just "x.png") (Just "y.avi")) oneOfEach)
      `shouldBe` Right ["x.png", "y.avi"]

  it "counts a base capture as a capture" $
    fmap outputPaths (applyOverrides noOverrides { captureTo = Just "x.png" } (drop 1 twoCaptures))
      `shouldBe` Right ["x.png"]

  it "rejects --capture-to with more than one capture" $
    isLeft (applyOverrides noOverrides { captureTo = Just "x.png" } twoCaptures) `shouldBe` True

  it "rejects --record-to with no recording" $
    isLeft (applyOverrides noOverrides { recordTo = Just "y.mov" } twoCaptures) `shouldBe` True

parseSpec :: Spec
parseSpec = describe "parseScenario" $ do

  it "parses select viewer" $
    onlyCommand [r|select viewer "Mandelbrot set"
|] $ \case
      SelectViewer n -> n `shouldBe` "Mandelbrot set"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses select tool" $
    onlyCommand [r|select tool "Trace"
|] $ \case
      SelectTool n -> n `shouldBe` "Trace"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses deselect tool" $
    onlyCommand [r|deselect tool
|] $ \case
      DeselectTool -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set parameter with an arithmetic value expression" $
    onlyCommand [r|set parameter max_iters to 100 + 50
|] $ \case
      SetParameter n pv -> do
        n `shouldBe` "max_iters"
        pv `shouldResolveTo` 150
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses print, whose value can name the project's variables" $
    onlyCommand [r|print text("n = ", max_iters + 1)
|] $ \case
      PrintValue _ -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set tool parameter" $
    onlyCommand [r|set tool parameter radius to 2
|] $ \case
      SetToolParameter n pv -> do
        n `shouldBe` "radius"
        pv `shouldResolveTo` 2
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set colorizer parameter, to a value or a quoted choice" $ do
    onlyCommand [r|set colorizer parameter period to 40
|] $ \case
      SetColorizerParameter n (Right pv) -> do
        n `shouldBe` "period"
        pv `shouldResolveTo` 40
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)
    onlyCommand [r|set colorizer parameter palette to "Two colors"
|] $ \case
      SetColorizerParameter n (Left choice) -> do
        n `shouldBe` "palette"
        choice `shouldBe` "Two colors"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses resize viewer" $
    onlyCommand [r|resize viewer to 800x600
|] $ \case
      ResizeViewer w h -> (w, h) `shouldBe` (800, 600)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer center" $
    onlyCommand [r|set viewer center to (1/2, 0)
|] $ \case
      SetViewerCenter (CartesianPoint px py) -> do
        px `shouldResolveTo` 0.5
        py `shouldResolveTo` 0
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer pixel size" $
    onlyCommand [r|set viewer pixel size to 1/128
|] $ \case
      SetViewerPixelSize pv -> pv `shouldResolveTo` (1/128)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer aspect" $
    onlyCommand [r|set viewer aspect to 1/2
|] $ \case
      SetViewerAspect pv -> pv `shouldResolveTo` 0.5
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses click at, Cartesian form" $
    onlyCommand [r|click at (-0.75, 0.1)
|] $ \case
      ClickAt (CartesianPoint px py) -> do
        px `shouldResolveTo` (-0.75)
        py `shouldResolveTo` 0.1
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses click at, complex form" $
    onlyCommand [r|click at -0.75 + 0.1i
|] $ \case
      ClickAt (ComplexPoint pz) -> case resolveComplex pz of
        Left err -> expectationFailure ("expected -0.75 + 0.1i, got error: " ++ err)
        Right z  -> z `shouldBe` ((-0.75) :+ 0.1)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses double-click at" $
    onlyCommand [r|double-click at (0, 0)
|] $ \case
      DoubleClickAt _ -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer view to halfplane" $
    onlyCommand [r|set viewer view to halfplane
|] $ \case
      SetViewerView HalfPlaneView -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer tiled to false" $
    onlyCommand [r|set viewer tiled to false
|] $ \case
      SetViewerTiled False -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses set viewer screen center to..." $
    onlyCommand [r|set viewer screen center to (0.5, -0.25)
|] $ \case
      SetViewerScreenCenter (CartesianPoint x y) -> do
        x `shouldResolveTo` 0.5
        y `shouldResolveTo` (-0.25)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses drag view from...to..." $
    onlyCommand [r|drag view from (0.25, 0.1) to (-0.3, 0.2)
|] $ \case
      DragViewFromTo (CartesianPoint x1 y1) (CartesianPoint x2 y2) -> do
        x1 `shouldResolveTo` 0.25
        y1 `shouldResolveTo` 0.1
        x2 `shouldResolveTo` (-0.3)
        y2 `shouldResolveTo` 0.2
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses drag from...to..." $
    onlyCommand [r|drag from (-0.75, 0.1) to (-0.7, 0.15)
|] $ \case
      DragFromTo (CartesianPoint x1 y1) (CartesianPoint x2 y2) -> do
        x1 `shouldResolveTo` (-0.75)
        y1 `shouldResolveTo` 0.1
        x2 `shouldResolveTo` (-0.7)
        y2 `shouldResolveTo` 0.15
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses press button" $
    onlyCommand [r|press button "Erase annotations"
|] $ \case
      PressButton n -> n `shouldBe` "Erase annotations"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses trigger refresh" $
    onlyCommand [r|trigger refresh
|] $ \case
      TriggerRefresh -> pure ()
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses trigger timer" $
    onlyCommand [r|trigger timer "tick"
|] $ \case
      TriggerTimer n -> n `shouldBe` "tick"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses wait for viewer" $
    onlyCommand [r|wait for viewer "Mandelbrot set"
|] $ \case
      WaitForViewer n -> n `shouldBe` "Mandelbrot set"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses load saved table" $
    onlyCommand [r|load saved table T
|] $ \case
      LoadSavedTables ns -> ns `shouldBe` Just ["T"]
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses load saved tables with several names" $
    onlyCommand [r|load saved tables T, U
|] $ \case
      LoadSavedTables ns -> ns `shouldBe` Just ["T", "U"]
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses load all saved tables" $
    onlyCommand [r|load all saved tables
|] $ \case
      LoadSavedTables ns -> ns `shouldBe` Nothing
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses capture viewer ... to ..." $
    onlyCommand [r|capture viewer "Mandelbrot set" to "out.png"
|] $ \case
      CaptureViewer n f -> (n, f) `shouldBe` ("Mandelbrot set", "out.png")
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses capture viewer ... base to ..." $
    onlyCommand [r|capture viewer "Mandelbrot set" base to "out.png"
|] $ \case
      CaptureViewerBase n f -> (n, f) `shouldBe` ("Mandelbrot set", "out.png")
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses capture viewer ... as preview" $
    onlyCommand [r|capture viewer "Mandelbrot set" as preview
|] $ \case
      CaptureViewerAsPreview n baseOnly -> (n, baseOnly) `shouldBe` ("Mandelbrot set", False)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses capture viewer ... base as preview" $
    onlyCommand [r|capture viewer "Mandelbrot set" base as preview
|] $ \case
      CaptureViewerAsPreview n baseOnly -> (n, baseOnly) `shouldBe` ("Mandelbrot set", True)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses assert ... is ... without a tolerance" $

    onlyCommand [r|assert viewer "Mandelbrot set" pixel (128, 128) is (0, 0, 0)
|] $ \case
      AssertPixel n px color tol -> do
        n `shouldBe` "Mandelbrot set"
        px `shouldBe` (128, 128)
        color `shouldBe` (0, 0, 0)
        tol `shouldBe` Nothing
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses assert ... is ... within a tolerance" $
    onlyCommand [r|assert viewer "Mandelbrot set" pixel (128, 128) is (0, 0, 0) within 4
|] $ \case
      AssertPixel _ _ _ tol -> tol `shouldBe` Just 4
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses a multi-command scenario, with comments" $
    case parseScenario [r|
# set up the view
select viewer "Mandelbrot set"
set parameter max_iters to 200

select tool "Trace"
click at (-0.75, 0.1)
capture viewer "Mandelbrot set" to "trace.png"
|] of
      Left (_, err) -> expectationFailure ("parse failed: " ++ err)
      Right cmds -> length cmds `shouldBe` 5

  it "rejects a number in scientific notation, saying how to write it" $
    case parseScenario "set viewer pixel size to 3.86e-4\n" of
      Left (_, err) -> err `shouldContain` "Write 0.000386 (or 3.86 * 10^(-4)) for the number"
      Right _ -> expectationFailure "expected `3.86e-4` to be rejected"

  it "rejects an unknown command" $

    shouldFailToParse [r|frobnicate viewer "x"
|]

  it "parses record viewer with a script" $
    onlyCommand [r|record viewer "Julia set" to "julia.mov" frames 60 fps 30 loop using "define animate(t):\n    C <- e^(2 pi i t)"
|] $ \case
      RecordMovie v path MovieOptions{..} (MovieScript script) -> do
        (v, path, moFrames, moFps, moLoop, moBase) `shouldBe` ("Julia set", "julia.mov", 60, 30, True, False)
        script `shouldBe` "define animate(t):\n    C <- e^(2 pi i t)"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses record viewer along a path" $
    onlyCommand [r|record viewer "Julia set" to "julia.avi" frames 10 fps 5 base moving C along -1, (0, 0.5), 0.25 + 0.5i
|] $ \case
      RecordMovie _ _ MovieOptions{..} (MoviePath var pts) -> do
        (moLoop, moBase) `shouldBe` (False, True)
        var `shouldBe` ComplexCoordinate "C"
        length pts `shouldBe` 3
        case pts of
          [ComplexPoint a, CartesianPoint x y, ComplexPoint _] -> do
            a `shouldResolveTo` (-1)
            x `shouldResolveTo` 0
            y `shouldResolveTo` 0.5
          _ -> expectationFailure "expected complex, Cartesian, complex points"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses record viewer with an inset" $
    onlyCommand [r|record viewer "Julia set" to "julia.mov" frames 10 fps 5 loop inset "Mandelbrot set" moving C along -1, 0
|] $ \case
      RecordMovie _ _ MovieOptions{..} (MoviePath (ComplexCoordinate "C") [_, _]) -> do
        (moLoop, moBase, moInset) `shouldBe` (True, False, Just ("Mandelbrot set", BottomRight))
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses record viewer moving a pair of real variables" $
    onlyCommand [r|record viewer "Orbit" to "orbit.mov" frames 10 fps 5 moving (a, b) along (1, 0), (1.4, 0.3)
|] $ \case
      RecordMovie _ _ _ (MoviePath coord [_, _]) -> coord `shouldBe` RealCoordinates "a" "b"
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "parses record viewer with an inset in a chosen corner" $
    onlyCommand [r|record viewer "Julia set" to "julia.mov" frames 10 fps 5 inset "Mandelbrot set" at top left moving C along -1, 0
|] $ \case
      RecordMovie _ _ MovieOptions{..} MoviePath{} ->
        moInset `shouldBe` Just ("Mandelbrot set", TopLeft)
      cmd -> expectationFailure ("wrong command shape: " ++ describeShape cmd)

  it "rejects record viewer without frames and fps" $
    shouldFailToParse [r|record viewer "Julia set" to "julia.mov" using "C <- t"
|]

  it "rejects a command missing its argument" $
    shouldFailToParse [r|select viewer
|]

describeShape :: Command -> String
describeShape = \case
  SelectViewer{}       -> "SelectViewer"
  SelectTool{}         -> "SelectTool"
  DeselectTool         -> "DeselectTool"
  SetParameter{}       -> "SetParameter"
  SetToolParameter{}   -> "SetToolParameter"
  SetColorizerParameter{} -> "SetColorizerParameter"
  ResizeViewer{}       -> "ResizeViewer"
  SetViewerCenter{}    -> "SetViewerCenter"
  SetViewerScreenCenter{} -> "SetViewerScreenCenter"
  SetViewerPixelSize{} -> "SetViewerPixelSize"
  SetViewerAspect{}    -> "SetViewerAspect"
  SetViewerView{}      -> "SetViewerView"
  SetViewerTiled{}     -> "SetViewerTiled"
  ClickAt{}            -> "ClickAt"
  DoubleClickAt{}      -> "DoubleClickAt"
  DragFromTo{}         -> "DragFromTo"
  DragViewFromTo{}     -> "DragViewFromTo"
  PressButton{}        -> "PressButton"
  TriggerRefresh       -> "TriggerRefresh"
  TriggerTimer{}       -> "TriggerTimer"
  WaitForViewer{}      -> "WaitForViewer"
  LoadSavedTables{}    -> "LoadSavedTables"
  CaptureViewer{}      -> "CaptureViewer"
  CaptureViewerBase{}  -> "CaptureViewerBase"
  CaptureViewerAsPreview{} -> "CaptureViewerAsPreview"
  AssertPixel{}        -> "AssertPixel"
  PrintValue{}         -> "PrintValue"
  RecordMovie{}        -> "RecordMovie"
