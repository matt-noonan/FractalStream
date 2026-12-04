{-# language QuasiQuotes, OverloadedStrings #-}
module Actor.EnsembleBuildSpec (spec) where

import Test.Hspec
import Data.Maybe (isNothing)

import Actor.Ensemble
import Actor.Viewer (SomeViewerWithContext(..))
import Actor.Viewer.Complex (ComplexViewer(..))
import Actor.Viewer.Lattice (Lattice(..), foldLatticePoint)
import Actor.Tool (Tool(..), ToolInfo(..))
import Actor.Script (overlayDrawLayer)
import Actor.Layout (Dimensions(..), Layout(..), Label(..), UIVariable(..), TabItem(..), Field(..), layoutTables, ButtonState(..), OverlayButton(..))
import Language.Table (newTable, tableCellCount, writeCell, readCell, tableDims, tableOrigin)
import Actor.SavedTables
import Data.Zip (isZip, readZip, writeZip, Packing(..))
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import GHC.Float (castWord64ToDouble)
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.Complex (Complex(..))
import Actor.SavedValues
import qualified Data.Map as Map
import Data.Color (red, blue)
import Actor.Configuration (Configuration(..))
import Actor.Event (runParsedToolScript)
import Language.Environment (SomeContext(..), SomeContext'(..), Context(EmptyContext), EnvironmentProxy(..), contextToEnv)
import Language.Type (TypeProxy(..), pattern Pair2Type, pattern Pair2)
import Language.Value (SomeValue(..))
import Language.Value.Evaluator (evaluateInContext)
import Language.Code (pprintCode)
import Data.DynamicValue

import qualified Data.Set as Set
import Data.List (isInfixOf)
import Text.RawString.QQ

import qualified Data.Yaml as YAML
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Control.Monad (forM_, void, (>=>))
import Data.Functor ((<&>))
import Actor.Metadata (ProjectMetadata(..))
import Codec.Picture (encodePng, generateImage, PixelRGB8(..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Base64 as B64



build :: String -> IO (Either String Ensemble)
build src = buildEnsembleFromScript src >>= \case
  Left (_, err) -> pure (Left err)
  Right ens     -> pure (Right ens)

shouldBuild :: String -> (Ensemble -> Expectation) -> Expectation
shouldBuild src check = build src >>= \case
  Left err  -> expectationFailure ("expected success, got error: " ++ err)
  Right ens -> check ens

shouldFailWith :: String -> String -> Expectation
shouldFailWith src needle = build src >>= \case
  Left err -> err `shouldSatisfy` isInfixOf needle
  Right _  -> expectationFailure "expected a build error, but it succeeded"

spec :: Spec
spec = do

  describe "a saved table in fixed point" $ do
    let readDoubles :: BL.ByteString -> [Double]
        readDoubles = go
          where go b | BL.null b = []
                     | otherwise = let (x, rest) = BL.splitAt 8 b
                                   in castWord64ToDouble (foldr (\w acc -> acc * 256 + fromIntegral w) 0 (BL.unpack x)) : go rest
        files yaml bin = Map.fromList [("t.yaml", BL8.pack yaml), ("t.bin", BL.pack bin)]
        close xs ys = length xs == length ys && and (zipWith (\x y -> abs (x - y) < 1e-9) xs ys)
    it "reads back its values, scaled to their ranges" $ do
      -- (0, 128, 255 of 255 over [0, 10], stored as differences)
      let yaml = "type: \"Table 1 of R\"\nsize: [3]\norigin: [0.0, 0.0]\nstep: [1.0, 1.0]\nencoding: fixed\nfile: t.bin\nbits: 8\ncomponents: 1\nranges: [[0, 10]]\n"
      case readTableAt (files yaml [0, 128, 127]) "t.yaml" of
        Left err -> expectationFailure err
        Right st -> readDoubles (stData st) `shouldSatisfy` close [0, 1280 / 255, 10]
    it "has a range for each layer, and its bytes shuffled" $ do
      -- (a 2 x 2 table, two layers of two cells: 0, 1 over [0, 1] and
      -- 20, 10 over [10, 20]; in 16 bits the values 0, 65535, 65535 and
      -- (0 - 65535) mod 65536 = 1, their low bytes then their high bytes)
      let yaml = "type: \"Table 2 of R\"\nsize: [2, 2]\norigin: [0.0, 0.0]\nstep: [1.0, 1.0]\nencoding: fixed\nfile: t.bin\nbits: 16\ncomponents: 1\nranges: [[0, 1], [10, 20]]\n"
      case readTableAt (files yaml [0, 0xff, 0xff, 0x01, 0, 0xff, 0xff, 0x00]) "t.yaml" of
        Left err -> expectationFailure err
        Right st -> readDoubles (stData st) `shouldSatisfy` close [0, 1, 20, 10]
    it "says what's wrong with its description" $ do
      let yaml = "type: \"Table 1 of R\"\nsize: [3]\norigin: [0.0, 0.0]\nstep: [1.0, 1.0]\nencoding: fixed\nfile: t.bin\nbits: 8\ncomponents: 1\nranges: [[0, 10], [0, 1]]\n"
      either (\e -> "needs 1" `isInfixOf` e) (const False) (readTableAt (files yaml [0, 1, 2]) "t.yaml") `shouldBe` True

  describe "buildEnsembleFromScript" $ do

    it "builds a single viewer with no config/setup/tools" $
      shouldBuild [r|
@viewer "Mandelbrot Set" over C
z : C := 0
iterate z -> z^2 + C until z escapes
color <- if stuck then black else rainbow(iterations / 20)
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        title <- getDynamic (cvTitle viewer)
        title `shouldBe` Right "Mandelbrot Set"
        tools <- getDynamic (cvTools viewer)
        length tools `shouldBe` 0

    it "attaches a tool to its named viewer" $
      shouldBuild [r|
@viewer "Mandelbrot Set" over C
z : C := 0
iterate z -> z^2 + C until z escapes

@tool "Trace" for "Mandelbrot Set" with shortcut T
on refresh:
  erase
on click:
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [tool] <- getDynamic (cvTools viewer)
        name <- getDynamic (tiName (toolInfo tool))
        name `shouldBe` Right "Trace"
        shortcut <- getDynamic (tiShortcut (toolInfo tool))
        shortcut `shouldBe` "T"

    it "builds an overlay apart from the viewer's tools" $
      shouldBuild [r|
@config "C"
p : C := 0

@viewer "V" over z
pass

@overlay for "V"
on refresh:
  erase
  draw point at p

@tool "Trace" for "V"
on click:
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        tools <- getDynamic (cvTools viewer)
        names <- mapM (getDynamic . tiName . toolInfo) tools
        names `shouldBe` [Right "Trace"]
        case cvOverlay viewer of
          Nothing -> expectationFailure "expected an overlay"
          Just overlay -> getDynamic (toolDrawLayer overlay) >>= (`shouldBe` overlayDrawLayer)

    it "rejects two overlays for one viewer" $
      [r|
@viewer "V" over z
pass

@overlay
on refresh:
  pass

@overlay for "V"
on refresh:
  pass
|] `shouldFailWith` "has more than one `@overlay`"

    it "gives a viewer its overlay's buttons, with their shortcuts" $
      shouldBuild [r|
@viewer "V" over z
pass

@overlay for "V"
button "Fill" with shortcut F
button "Reset"
on button "Fill":
  pass
on button "Reset":
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [ (obLabel b, obShortcut b) | b <- cvOverlayButtons viewer ] `shouldBe` [("Fill", "F"), ("Reset", "")]

    it "greys out an overlay's button by its `enabled if`, as the configuration changes" $
      shouldBuild [r|
@config "C"
k : Z := 0

@viewer "V" over z
pass

@overlay for "V"
button "Fill" with shortcut f enabled if k = 1
on button "Fill":
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [b] <- pure (cvOverlayButtons viewer)
        bsNeeds (obState b) `shouldBe` Just "k = 1"
        getDynamic (bsEnabled (obState b)) `shouldReturn` False
        Just cfg <- getDynamic (ensembleConfiguration ens)
        (k : _) <- textBoxes (coContents cfg)
        setValue k "1"
        getDynamic (bsEnabled (obState b)) `shouldReturn` True

    it "greys out a tool's button by its `enabled if`, as the tool's values change" $
      shouldBuild [r|
@viewer "V" over z
pass

@tool "T" for "V"
path : List of C := []
button "Compute" enabled if length(path) >= 2
button "Clear"
on button "Compute":
  pass
on button "Clear":
  path <- []
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [tool] <- getDynamic (cvTools viewer)
        Just cfg <- getDynamic (toolConfig tool)
        leaves <- layoutLeaves (coContents cfg)
        [(compute, computeState), (_, clearState)] <- sequence [ (,st) <$> getDynamic l | Button l st <- leaves ]
        compute `shouldBe` "Compute"
        bsNeeds clearState `shouldBe` Nothing
        bsNeeds computeState `shouldBe` Just "length(path) >= 2"
        getDynamic (bsEnabled computeState) `shouldReturn` False
        [path] <- textBoxes (coContents cfg)
        setValue path "[1, 2]"
        getDynamic (bsEnabled computeState) `shouldReturn` True

    it "lets a button's `enabled if` say a value escapes, or vanishes" $
      shouldBuild [r|
@config "C"
p : C := 0

@viewer "V" over z
pass

@overlay for "V"
button "Far" enabled if p escapes
button "Near" enabled if p vanishes
on button "Far":
  pass
on button "Near":
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [far, near] <- pure (cvOverlayButtons viewer)
        getDynamic (bsEnabled (obState far)) `shouldReturn` False
        getDynamic (bsEnabled (obState near)) `shouldReturn` True
        Just cfg <- getDynamic (ensembleConfiguration ens)
        (p : _) <- textBoxes (coContents cfg)
        setValue p "100"
        getDynamic (bsEnabled (obState far)) `shouldReturn` True
        getDynamic (bsEnabled (obState near)) `shouldReturn` False

    it "says `stuck` cannot be used in a button's `enabled if`" $
      [r|
@viewer "V" over z
pass

@overlay for "V"
button "Go" enabled if stuck
on button "Go":
  pass
|] `shouldFailWith` "`enabled if` for \"Go\": `stuck` cannot be used here."

    it "rejects a button's `enabled if` that isn't a truth value" $
      [r|
@viewer "V" over z
pass

@tool "T" for "V"
n : Z := 0
button "Go" enabled if n + 1
on button "Go":
  pass
|] `shouldFailWith` "`enabled if` for \"Go\": I expected"

    it "rejects an overlay's button's `enabled if` that reads a tool's values" $
      [r|
@viewer "V" over z
pass

@tool "T" for "V"
n : Z := 0
on refresh:
  pass

@overlay for "V"
button "Go" enabled if n > 0
on button "Go":
  pass
|] `shouldFailWith` "`enabled if` for \"Go\": No variable named n"

    it "gives a viewer its overlay's timers" $
      shouldBuild [r|
@config "C"
n : Z := 0

@viewer "V" over z
pass

@overlay for "V"
on timer "tick" every 40 ms:
  n <- n + 1
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        cvOverlayTimers viewer `shouldBe` [("tick", 40)]

    it "rejects an overlay's button with a tool's shortcut" $
      [r|
@viewer "V" over z
pass

@tool "Fill tool" for "V" with shortcut f
on click:
  pass

@overlay for "V"
button "Fill" with shortcut F
on button "Fill":
  pass
|] `shouldFailWith` "the tool `Fill tool` and the overlay's button \"Fill\" both have the shortcut f"

    it "rejects a shortcut the viewer uses itself" $
      [r|
@viewer "V" over z
pass

@overlay for "V"
button "Next" with shortcut n
on button "Next":
  pass
|] `shouldFailWith` "is taken: in a viewer, n picks Navigate"

    it "rejects a shortcut longer than one key" $
      [r|
@viewer "V" over z
pass

@tool "T" with shortcut tt
on click:
  pass
|] `shouldFailWith` "should be one key, not `tt`"

    it "type-checks an overlay when the project is built" $
      [r|
@viewer "V" over z
pass

@overlay
on refresh:
  draw point at nowhere
|] `shouldFailWith` "nowhere"

    it "wires the new viewer/tool attributes through to the built values" $
      shouldBuild [r|
@viewer "Mandelbrot Set" over C
z : C := 0
iterate z -> z^2 + C until z escapes

@tool "Trace" for "Mandelbrot Set"
setup:
  draw layer: 5
  refresh on activate: false
  refresh can update: true
on refresh:
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        pixelVar <- getDynamic (cvPixel viewer)
        pixelVar `shouldBe` Right (Just "pixel_size")
        [tool] <- getDynamic (cvTools viewer)
        layer <- getDynamic (toolDrawLayer tool)
        layer `shouldBe` 5
        onActivate <- getDynamic (toolRefreshOnActivate tool)
        onActivate `shouldBe` False
        canUpdate <- getDynamic (toolRefreshCanUpdate tool)
        canUpdate `shouldBe` True

    it "builds a tool's own declarations into its own configuration panel" $
      shouldBuild [r|
@viewer "V" over z
pass

@tool "Demo" for "V" with shortcut x
r : R as "R =" := 1
theta : R as "θ =" := pi/4
on refresh:
  r <- r + theta
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [tool] <- getDynamic (cvTools viewer)

        varNames <- getDynamic (toolVars tool)
        varNames `shouldBe` Set.fromList ["r", "theta"]

        mcfg <- getDynamic (toolConfig tool)
        case mcfg of
          Nothing -> expectationFailure "expected a per-tool configuration"
          Just _  -> pure ()

        -- The same (unmodified) runtime machinery a classic YAML tool's
        -- own `configuration:` key already goes through: combine the
        -- tool's own config with the *real* ensemble context (not an
        -- empty stand-in -- every ensemble now always has at least
        -- `max_iters`/`escape_radius`/`vanishing_radius` bound, via the
        -- automatically-provided "Iteration settings" group, which a
        -- tool's own bookkeeping always needs to resolve regardless of
        -- whether its own handler body references them), and confirm
        -- the tool's own `r`/`theta` resolve inside its handler too.
        script <- getDynamic (toolScript tool)
        Just ensembleCfg <- getDynamic (ensembleConfiguration ens)
        SomeContext' eEnsembleArgs <- layoutToArgs (coContents ensembleCfg)
        case eEnsembleArgs of
          Left err -> expectationFailure ("layoutToArgs failed: " ++ err)
          Right ensembleArgs ->
            buildToolContext ensembleArgs mcfg >>= \case
              Left err -> expectationFailure ("buildToolContext failed: " ++ err)
              Right (SomeContext ctx) ->
                case runParsedToolScript script (contextToEnv ctx) of
                  Left (_, err) -> expectationFailure
                    ("tool script failed to resolve its own config variables: " ++ err)
                  Right _ -> pure ()

    it "defaults a tool with no declarations to no configuration panel" $
      shouldBuild [r|
@viewer "V" over z
pass

@tool "Demo" for "V"
on refresh:
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        [tool] <- getDynamic (cvTools viewer)
        mcfg <- getDynamic (toolConfig tool)
        case mcfg of
          Nothing -> pure ()
          Just _  -> expectationFailure "expected no per-tool configuration"
        varNames <- getDynamic (toolVars tool)
        varNames `shouldBe` Set.empty

    it "defaults a tool's target to the sole viewer when `for=` is omitted" $
      shouldBuild [r|
@viewer "Only One" over z
pass

@tool "T"
on refresh:
  pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        tools <- getDynamic (cvTools viewer)
        length tools `shouldBe` 1

    it "combines multiple @config stanzas into one Configuration" $
      shouldBuild [r|
@config "Dynamics"
a : Z := 1

@config "Coloring"
b : Z := 2

@config "Dynamics"
c : Z := 3

@viewer "V" over z
setup:
  colorizer: Manual
pass
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          -- One tab per title, in order of first appearance, with
          -- stanzas sharing a title merged into one tab.
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> do
              tabs <- getDynamic tabsV
              labels <- mapM (getDynamic . tiLabel) tabs
              [ l | Label l <- labels ] `shouldBe` ["Dynamics", "Coloring", "Color settings", "Iteration settings"]
              pages <- mapM (getDynamic . tiBody) tabs
              sizes <- mapM (\case { Vertical v -> length <$> getDynamic v; _ -> pure (-1) }) pages
              sizes `shouldBe` [2, 1, 1, 3]
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "builds a row: block into a Horizontal layout" $
      shouldBuild [r|
@config "Configuration"
row:
  a : Z := 1
  b : Z := 2
c : Z := 3
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          -- Two tabs, not one: every ensemble now also gets an
          -- automatically-provided "Iteration settings" tab
          -- (max_iters/escape_radius/vanishing_radius) appended after whatever
          -- the script's own @config declares.
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [Horizontal rowV, _declItem] -> do
                    rowItems <- getDynamic rowV
                    length rowItems `shouldBe` 2
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "builds consecutive tab: blocks into one Tabbed layout" $
      shouldBuild [r|
@config "Configuration"
tab "First":
  a : Z := 1
  b : Z := 2
tab "Second":
  c : Z := 3
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [Tabbed innerTabsV] -> do
                    tabs <- getDynamic innerTabsV
                    labels <- mapM (getDynamic . tiLabel) tabs
                    [ l | Label l <- labels ] `shouldBe` ["First", "Second"]
                    pages <- mapM (getDynamic . tiBody) tabs
                    sizes <- mapM (\case { Vertical v -> length <$> getDynamic v; _ -> pure (-1) }) pages
                    sizes `shouldBe` [2, 1]
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "makes a @config color picker reactive to edits \
       \(regression: a frozen Mapped used to silently ignore them)" $
      shouldBuild [r|
@config "Configuration"
c : Color := red
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [ColorPicker _ _ colorP] -> do
                    getDynamic (dyn colorP) >>= (`shouldBe` Right red)
                    setValue (source colorP) "blue"
                    getDynamic (dyn colorP) >>= (`shouldBe` Right blue)
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "makes a @config field's text box genuinely reactive to edits \
       \(regression: a frozen Mapped used to silently ignore them)" $
      shouldBuild [r|
@config "Configuration"
maxIters : Z := 100
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [TextBox _ UIVariable{exprValue}] -> do
                    initialValue <- getDynamic (dyn exprValue)
                    case initialValue of
                      Left err -> expectationFailure ("expected the initial value to parse, got: " ++ err)
                      Right _  -> pure ()
                    setValue (source exprValue) "not a number"
                    editedValue <- getDynamic (dyn exprValue)
                    case editedValue of
                      Right _ -> expectationFailure
                        "editing the text box didn't re-parse (or re-parsed and accepted invalid input) -- the value never changed"
                      Left _  -> pure ()
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "renders a small Real default as fixed-point text, not scientific notation \
       \that silently mis-parses via implicit multiplication with e \
       \(regression: show (0.05 :: Double) == \"5.0e-2\", which re-parses as 5.0 * e - 2)" $
      shouldBuild [r|
@config "Configuration"
x : R := 0.05
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [TextBox _ UIVariable{exprValue}] -> do
                    initialText <- getDynamic (source exprValue)
                    initialText `shouldSatisfy` notElem 'e'
                    getDynamic (dyn exprValue) >>= \case
                      Left err -> expectationFailure ("expected the initial value to parse, got: " ++ err)
                      Right (SomeValue EmptyEnvProxy RealType v) ->
                        evaluateInContext EmptyContext v `shouldBe` 0.05
                      Right _ -> expectationFailure "expected an empty-environment Real value"
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "round-trips a List-typed config field's default value \
       \(regression: toUserString strips brackets for display, so re-parsing \
       \needs parseInputValue, which re-adds them, not plain parseValue)" $
      shouldBuild [r|
@config "Configuration"
xs : List of Z := [1, 2, 3]
|] $ \ens -> do
        mcfg <- getDynamic (ensembleConfiguration ens)
        case mcfg of
          Nothing -> expectationFailure "expected a Configuration"
          Just cfg -> case coContents cfg of
            Tabbed tabsV -> getDynamic tabsV >>= \case
              [TabItem _ bodyV, _implicitTab] -> getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \case
                  [TextBox _ UIVariable{exprValue}] ->
                    getDynamic (dyn exprValue) >>= \case
                      Left err -> expectationFailure ("expected the initial value to parse, got: " ++ err)
                      Right (SomeValue EmptyEnvProxy (ListType IntegerType) v) ->
                        evaluateInContext EmptyContext v `shouldBe` [1, 2, 3]
                      Right _ -> expectationFailure "expected an empty-environment List of Integer value"
                  other -> expectationFailure ("unexpected tab body items: " ++ show (length other))
                _ -> expectationFailure "expected the tab body to be Vertical"
              other -> expectationFailure ("expected two tabs (the script's own, plus the implicit one), got " ++ show (length other))
            _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "automatically provides max_iters/escape_radius/vanishing_radius in an \
       \\"Iteration settings\" tab, with the right types and defaults, \
       \even when the script declares no @config at all" $
      shouldBuild [r|
@viewer "V" over z
setup:
  colorizer: Manual
pass
|] $ \ens -> do
        Just cfg <- getDynamic (ensembleConfiguration ens)
        case coContents cfg of
          Tabbed tabsV -> getDynamic tabsV >>= \case
            -- (after the viewer's "Color settings")
            [_colors, TabItem titleV bodyV] -> do
              Label title <- getDynamic titleV
              title `shouldBe` "Iteration settings"
              getDynamic bodyV >>= \case
                Vertical itemsV -> getDynamic itemsV >>= \items -> do
                  length items `shouldBe` 3
                  let uivars = [ uv | TextBox _ uv <- items ]
                  length uivars `shouldBe` 3
                  values <- mapM (getDynamic . dyn . exprValue) uivars
                  case values of
                    [ Right (SomeValue EmptyEnvProxy IntegerType i)
                      , Right (SomeValue EmptyEnvProxy RealType r1)
                      , Right (SomeValue EmptyEnvProxy RealType r2) ] -> do
                      evaluateInContext EmptyContext i  `shouldBe` 100
                      evaluateInContext EmptyContext r1 `shouldBe` 10
                      evaluateInContext EmptyContext r2 `shouldBe` 0.0001
                    _ -> expectationFailure ("expected Z, R, R defaults 100/10/0.0001, got: " ++ show (length values) ++ " values")
                _ -> expectationFailure "expected the tab body to be Vertical"
            other -> expectationFailure ("expected \"Color settings\" and the implicit tab, got " ++ show (length other))
          _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "lets explicit `iteration limit:`/`escape radius:`/`vanishing radius:` settings override \
       \still point at the script's own custom-named variable instead of \
       \the automatic max_iters/escape_radius/vanishing_radius/pixel_size" $
      shouldBuild [r|
@config "Configuration"
myLimit : Z := 50
myEscape : R := 5
myVanish : R := 0.01

@viewer "V" over z
setup:
  iteration limit: myLimit
  escape radius: myEscape
  vanishing radius: myVanish
color <- if pixel_size > 0 then black else white
|] $ \_ -> pure ()

    it "lets a script declare an automatic setting itself, in the \
       \\"Iteration settings\" tab, which then has the others too" $
      shouldBuild [r|
@config "Iteration settings"
vanishing_radius : R as "Vanishing radius: " := 0.01

@viewer "V" over z
setup:
  colorizer: Manual
iterate z -> z^2 until z vanishes
|] $ \ens -> do
        Just cfg <- getDynamic (ensembleConfiguration ens)
        case coContents cfg of
          Tabbed tabsV -> do
            tabs <- getDynamic tabsV
            labels <- mapM (getDynamic . tiLabel) tabs
            -- (the script's own "Iteration settings" come before the viewer's
            -- "Color settings")
            [ l | Label l <- labels ] `shouldBe` ["Iteration settings", "Color settings"]
            pages <- mapM (getDynamic . tiBody) tabs
            case pages of
              [Vertical itemsV, _] -> getDynamic itemsV >>= \items -> do
                values <- mapM (getDynamic . dyn . exprValue) [ uv | TextBox _ uv <- items ]
                case values of
                  [ Right (SomeValue EmptyEnvProxy RealType v)
                    , Right (SomeValue EmptyEnvProxy IntegerType i)
                    , Right (SomeValue EmptyEnvProxy RealType e) ] -> do
                    evaluateInContext EmptyContext v `shouldBe` 0.01
                    evaluateInContext EmptyContext i `shouldBe` 100
                    evaluateInContext EmptyContext e `shouldBe` 10
                  _ -> expectationFailure ("expected R, Z, R settings, got " ++ show (length values))
              _ -> expectationFailure "expected one Vertical tab body"
          _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "lets a script declare an automatic setting in a tab of its own" $
      shouldBuild [r|
@config "Configuration"
max_iters : Z := 50

@viewer "V" over z
setup:
  colorizer: Manual
iterate z -> z^2 until z escapes
|] $ \ens -> do
        Just cfg <- getDynamic (ensembleConfiguration ens)
        case coContents cfg of
          Tabbed tabsV -> do
            tabs <- getDynamic tabsV
            labels <- mapM (getDynamic . tiLabel) tabs
            [ l | Label l <- labels ] `shouldBe` ["Configuration", "Color settings", "Iteration settings"]
            pages <- mapM (getDynamic . tiBody) tabs
            sizes <- mapM (\case { Vertical v -> length <$> getDynamic v; _ -> pure (-1) }) pages
            sizes `shouldBe` [1, 1, 2]
          _ -> expectationFailure "expected the top-level Configuration layout to be Tabbed"

    it "rejects a script's own automatic setting of the wrong type" $
      [r|
@config "Configuration"
max_iters : R := 50

@viewer "V" over z
pass
|] `shouldFailWith` "automatic iteration settings"

    it "still rejects an automatic setting declared twice by the script" $
      [r|
@config "Configuration"
max_iters : Z := 50
max_iters : Z := 60

@viewer "V" over z
pass
|] `shouldFailWith` "defined twice"

    it "a nullary event handler (`on refresh:`) can now reference the \
       \automatically-provided `pixel_size` (regression: it previously had \
       \no way to name the per-pixel scale at all for this handler kind)" $
      shouldBuild [r|
@viewer "V" over z
color <- black

@tool "T" with shortcut t
on refresh:
  scale : R := pixel_size * 2
|] $ \_ -> pure ()

    it "remembers its own source text, for a frontend's save path to write back out" $
      let src = "@viewer \"V\" over z\npass\n"
      in shouldBuild src $ \ens -> do
           msrc <- getDynamic (ensembleSourceScript ens)
           msrc `shouldBe` src

    it "encodeEnsemble writes a script-built ensemble's text back out verbatim" $
      let src = "@viewer \"V\" over z\npass\n"
      in shouldBuild src $ \ens -> do
           bytes <- encodeEnsemble ens
           case YAML.decodeEither' bytes of
             Left err -> expectationFailure ("re-decoding the saved bytes failed: " ++ show err)
             Right (Object o) -> case KM.lookup "script" o of
               Just (String t) -> Text.unpack t `shouldBe` src
               _ -> expectationFailure "expected a `script:` key with a string value"
             Right _ -> expectationFailure "expected a YAML object"

    it "encodeEnsemble writes the script as a readable block that reads back \
       \exactly, even with characters libyaml won't put in one by itself" $
      forM_ [ ("a character outside the Basic Multilingual Plane",
                 "@viewer \"V\" over z\n# 𝑖 is U+1D456\npass\n", True)
            , ("no final newline", "@viewer \"V\" over z\npass", True)
            , ("extra final newlines", "@viewer \"V\" over z\npass\n\n\n", True)
            , ("trailing spaces", "@viewer \"V\" over z\npass  \n", True)
            , ("a tab", "@viewer \"V\" over z\n# a\ttab\npass\n", True)
            , ("a carriage return", "@viewer \"V\" over z\r\npass\r\n", False)
            ] $ \(what, src, readable) -> shouldBuild src $ \ens -> do
        bytes <- encodeEnsemble ens
        (what, BS.isPrefixOf "format: 1\nscript: |" bytes) `shouldBe` (what, readable)
        case YAML.decodeEither' bytes of
          Right (Object o) -> (what, KM.lookup "script" o) `shouldBe` (what, Just (String (Text.pack src)))
          other -> expectationFailure (what ++ ": " ++ show (fmap (const ()) other))

    it "projectStateKeys and withProjectKeys: a project's state, put back on \
       \its file, gives the project with that state and its own script, \
       \metadata and manifest" $ do
      let original = BS.concat
            [ "script: |\n  @viewer \"V\" over z\n  pass\n"
            , "metadata:\n  title: The original\n"
            , "manifest:\n  tables:\n    T: kept\n"
            , "values:\n  x: '1'\n" ]
          changed = BS.concat
            [ "script: |\n  @viewer \"V\" over z\n  # edited\n  pass\n"
            , "metadata:\n  title: Another\n"
            , "manifest:\n  tables:\n    T: other\n"
            , "values:\n  x: '2'\n"
            , "web-properties:\n  viewers: {}\n" ]
      keys <- either (fail . ("projectStateKeys: " ++)) pure (projectStateKeys changed)
      KM.keys keys `shouldMatchList` ["values", "web-properties"]
      combined <- either (fail . ("withProjectKeys: " ++)) pure (withProjectKeys keys original)
      case YAML.decodeEither' combined of
        Right (Object o) -> do
          KM.lookup "script" o `shouldBe` Just (String "@viewer \"V\" over z\npass\n")
          (KM.lookup "metadata" o >>= \case Object m -> KM.lookup "title" m; _ -> Nothing)
            `shouldBe` Just (String "The original")
          (KM.lookup "manifest" o >>= \case
              Object m -> KM.lookup "tables" m >>= \case Object t -> KM.lookup "T" t; _ -> Nothing
              _ -> Nothing) `shouldBe` Just (String "kept")
          (KM.lookup "values" o >>= \case Object v -> KM.lookup "x" v; _ -> Nothing) `shouldBe` Just (String "2")
          KM.member "web-properties" o `shouldBe` True
        other -> expectationFailure ("expected a YAML object, got " ++ show (fmap (const ()) other))

    it "encodeEnsemble omits scenarios: when there are none, and includes it \

       \with the scenario's name and commands when there are" $
      let src = "@viewer \"V\" over z\npass\n"
      in shouldBuild src $ \ens -> do
           bytesEmpty <- encodeEnsemble ens
           case YAML.decodeEither' bytesEmpty of
             Right (Object o) -> KM.member "scenarios" o `shouldBe` False
             _ -> expectationFailure "expected a YAML object"

           name <- newVariable "Scenario 1"
           commands <- newVariable "click at 0"
           setValue' (ensembleScenarios ens) [NamedScenario name commands]
           bytesWith <- encodeEnsemble ens
           case YAML.decodeEither' bytesWith of
             Right (Object o) -> case KM.lookup "scenarios" o of
               Just (Array (V.toList -> [Object s])) -> do
                 KM.lookup "name" s `shouldBe` Just (String "Scenario 1")
                 KM.lookup "commands" s `shouldBe` Just (String "click at 0")
               other -> expectationFailure ("expected a one-element scenarios list, got " ++ show other)
             _ -> expectationFailure "expected a YAML object"

    it "keeps a project file's other top-level keys (e.g. a frontend's \
       \`wx-properties:`) and writes them back out unchanged" $ do
      dir <- getTemporaryDirectory
      let path = dir </> "fractalstream-frontend-properties-test.fs"
      writeFile path (unlines
        [ "script: |"
        , "  @viewer \"V\" over z"
        , "  pass"
        , "wx-properties:"
        , "  viewers:"
        , "    V:"
        , "      width: 320"
        , "      center: [1.5, -2]"
        ])
      result <- parseEnsembleFromFile path
      removeFile path
      case result of
        Left err -> expectationFailure err
        Right ens -> do
          props <- getDynamic (ensembleFrontendProperties ens)
          KM.keys props `shouldBe` ["wx-properties"]
          bytes <- encodeEnsemble ens
          case YAML.decodeEither' bytes of
            Right (Object o) ->
              KM.lookup "wx-properties" o `shouldBe` KM.lookup "wx-properties" props
            _ -> expectationFailure "expected a YAML object"

    it "reads and writes a project's metadata, keeping unknown metadata \
       \keys, and writes the script first" $ do
      let png = BSL.toStrict (encodePng (generateImage (\_ _ -> PixelRGB8 1 2 3) 2 2))
      result <- withProjectFile (unlines
        [ "metadata:"
        , "  title: A title"
        , "  description: |"
        , "    Line one."
        , "    Line two."
        , "  preview-commands: |"
        , "    capture viewer \"V\" as preview"
        , "  preview: " ++ BS8.unpack (B64.encode png)
        , "  author: Someone"
        , "script: |"
        , "  @viewer \"V\" over z"
        , "  pass"
        ]) parseEnsembleFromFile
      case result of
        Left err -> expectationFailure err
        Right ens -> do
          md <- getDynamic (ensembleMetadata ens)
          mdTitle md `shouldBe` Just "A title"
          mdDescription md `shouldBe` Just "Line one.\nLine two.\n"
          mdPreviewCommands md `shouldBe` Just "capture viewer \"V\" as preview\n"
          mdPreview md `shouldBe` Just png
          KM.keys (mdOther md) `shouldBe` ["author"]
          props <- getDynamic (ensembleFrontendProperties ens)
          KM.keys props `shouldBe` []
          bytes <- encodeEnsemble ens
          BS8.unpack (BS.take 18 bytes) `shouldBe` "format: 1\nscript: "
          reread <- withProjectFile (BS8.unpack bytes) parseEnsembleFromFile
          case reread of
            Left err -> expectationFailure err
            Right ens' -> do
              md' <- getDynamic (ensembleMetadata ens')
              md' `shouldBe` md

    it "writes metadata with characters outside the Basic Multilingual \
       \Plane (like 𝝎) as they are, not escaped" $ do
      let src = TE.encodeUtf8 (Text.pack (unlines
            [ "script: |", "  @viewer \"V\" over z", "  pass"
            , "metadata:", "  title: 𝝎 and 𝑖", "  description: |"
            , "    For each 𝝎_0;", "    and θ." ]))
      loadProjectBytes "test.fs" src >>= \case
        Right (Built ens) -> do
          bytes <- encodeEnsemble ens
          let out = Text.unpack (TE.decodeUtf8 bytes)
          out `shouldSatisfy` isInfixOf "title: 𝝎 and 𝑖"
          out `shouldSatisfy` isInfixOf "description: |\n    For each 𝝎_0;\n    and θ.\n"
          out `shouldSatisfy` (not . isInfixOf "\\U")
          loadProjectBytes "test.fs" bytes >>= \case
            Right (Built ens') -> do
              md <- getDynamic (ensembleMetadata ens)
              md' <- getDynamic (ensembleMetadata ens')
              md' `shouldBe` md
            _ -> expectationFailure "the saved project didn't load"
        _ -> expectationFailure "the project didn't load"

    it "drops a metadata preview that isn't a base64 PNG, but still opens \
       \the project" $ do
      result <- withProjectFile (unlines
        [ "script: |"
        , "  @viewer \"V\" over z"
        , "  pass"
        , "metadata:"
        , "  title: Still here"
        , "  preview: " ++ BS8.unpack (B64.encode "not a png")
        ]) parseEnsembleFromFile
      case result of
        Left err -> expectationFailure err
        Right ens -> do
          md <- getDynamic (ensembleMetadata ens)
          mdTitle md `shouldBe` Just "Still here"
          mdPreview md `shouldBe` Nothing

    it "carries a project's scenarios, metadata, and frontend keys over \
       \to a rebuilt ensemble" $ do
      result <- withProjectFile (unlines
        [ "script: |"
        , "  @viewer \"V\" over z"
        , "  pass"
        , "metadata:"
        , "  title: Carried"
        , "scenarios:"
        , "  - name: s"
        , "    commands: |"
        , "      select viewer \"V\""
        , "wx-properties:"
        , "  viewers: {}"
        ]) parseEnsembleFromFile
      Right rebuilt <- buildEnsembleFromScript "@viewer \"V\" over z\npass\n"
      case result of
        Left err -> expectationFailure err
        Right ens -> do
          carryOverProjectState ens rebuilt
          md <- getDynamic (ensembleMetadata rebuilt)
          mdTitle md `shouldBe` Just "Carried"
          scenarios <- getDynamic (ensembleScenarios rebuilt)
          length scenarios `shouldBe` 1
          props <- getDynamic (ensembleFrontendProperties rebuilt)
          KM.keys props `shouldBe` ["wx-properties"]

    it "carries a table over to a rebuilt ensemble that declares it with \
       \the same name and type, and only then" $ do
      let tablesOf ens = getDynamic (ensembleConfiguration ens)
                           >>= maybe (pure []) (layoutTables . coContents)
          tableNamed ens n = tablesOf ens >>= \ts -> case [ v | (n', _, v) <- ts, n' == n ] of
            v : _ -> pure v
            [] -> fail ("no table named " ++ n)
          declares decls = unlines (["@config \"Configuration\""] ++ decls ++ ["@viewer \"V\" over z", "pass"])
      Right old <- buildEnsembleFromScript (declares
        [ "T : Table 2 of C", "U : Table 1 of Z", "W : Table 2 of R" ])
      Right new <- buildEnsembleFromScript (declares
        [ "T : Table 2 of C", "U : Table 1 of R", "W2 : Table 2 of R" ])
      Just t <- newTable ComplexType [3, 2] (0, 0) (1, 1)
      Just u <- newTable IntegerType [4] (0, 0) (1, 1)
      Just w <- newTable RealType [2, 2] (0, 0) (1, 1)
      forM_ [("T", t), ("U", u), ("W", w)] $ \(n, tbl) -> tableNamed old n >>= \v -> setValue' v tbl
      carryOverProjectState old new
      -- (same name and type: carried; another type, or another name: not)
      (getDynamic . dyn =<< tableNamed new "T") >>= (`shouldBe` t)
      (tableCellCount <$> (getDynamic . dyn =<< tableNamed new "U")) >>= (`shouldBe` 0)
      (tableCellCount <$> (getDynamic . dyn =<< tableNamed new "W2")) >>= (`shouldBe` 0)

    it "saves the tables that aren't empty, and puts them back from the \
       \project file" $ do
      let src = unlines
            [ "@config \"Configuration\""
            , "T : Table 3 of C x Z"
            , "B : Table 1 of Boolean"
            , "E : Table 2 of R"
            , "@viewer \"V\" over z"
            , "pass" ]
          tableNamed ens n = ensembleTables ens >>= \ts -> case [ v | (n', _, v) <- ts, n' == n ] of
            v : _ -> pure v
            [] -> fail ("no table named " ++ n)
          pairT = Pair2Type ComplexType IntegerType
      Right ens <- buildEnsembleFromScript src
      Just t <- newTable pairT [2, 3, 2] (-1, 1) (0.5, 0.5)
      forM_ [ [j, k, l] | j <- [1, 2], k <- [1 .. 3], l <- [1, 2] ] $ \ixs -> let (j, k, l) = (ixs !! 0, ixs !! 1, ixs !! 2) in
        writeCell pairT t ixs (Pair2 (fromIntegral j :+ fromIntegral k) (fromIntegral l))
      Just b <- newTable BooleanType [3] (0, 0) (1, 1)
      _ <- writeCell BooleanType b [2] True
      tableNamed ens "T" >>= \v -> setValue' v t
      tableNamed ens "B" >>= \v -> setValue' v b
      saved <- ensembleTables ens >>= captureTables
      Map.keys saved `shouldBe` ["B", "T"]
      fmap stType (Map.lookup "T" saved) `shouldBe` Just "Table 3 of (ℂ × ℤ)"
      summaries <- ensembleTables ens >>= summarizeTables
      summaries `shouldMatchList` [TableSummary "T" [2, 3, 2] (12 * 20), TableSummary "B" [3] 3]
      -- (saved with its tables: a .fsz archive, its project.fs with a
      -- manifest, and two files a table: its description and its data)
      setValue' (ensembleSavedTables ens) saved
      bytes <- encodeEnsemble ens
      isZip bytes `shouldBe` True
      projectFileName "saved.fs" bytes `shouldBe` "saved.fsz"
      Right entries <- pure (readZip bytes)
      map fst entries `shouldBe` ["project.fs", "tables/B.yaml", "tables/B.bin", "tables/T.yaml", "tables/T.bin"]
      Just projectFs <- pure (lookup "project.fs" entries)
      BS.isInfixOf "    T: tables/T.yaml" (BL.toStrict projectFs) `shouldBe` True
      Just described <- pure (lookup "tables/T.yaml" entries)
      let describedLines = lines (Text.unpack (TE.decodeUtf8 (BL.toStrict described)))
      init describedLines `shouldBe`
        [ "type: \"Table 3 of (ℂ × ℤ)\"", "size: [2, 3, 2]", "origin: [-1.0, 1.0]"
        , "step: [0.5, 0.5]", "encoding: raw", "file: T.bin" ]
      map length (words (last describedLines)) `shouldBe` [7, 64]
      Right loaded <- parseEnsembleFromBytes "saved.fsz" bytes
      fromFile <- getDynamic (ensembleSavedTables loaded)
      Map.keys fromFile `shouldBe` Map.keys saved
      fmap stData (Map.lookup "T" fromFile) `shouldBe` fmap stData (Map.lookup "T" saved)
      warnings <- ensembleTables loaded >>= \ts -> applySavedTables ts fromFile
      warnings `shouldBe` []
      t' <- getDynamic . dyn =<< tableNamed loaded "T"
      tableDims t' `shouldBe` [2, 3, 2]
      tableOrigin t' `shouldBe` (-1, 1)
      forM_ [ [j, k, l] | j <- [1, 2], k <- [1 .. 3], l <- [1, 2] ] $ \ixs ->
        readCell pairT t' ixs `shouldBe` readCell pairT t ixs
      b' <- getDynamic . dyn =<< tableNamed loaded "B"
      map (readCell BooleanType b' . pure) [1, 2, 3] `shouldBe` map Just [False, True, False]
      -- (an empty table isn't saved, and no saved tables means a plain
      -- .fs, with no manifest)
      (tableCellCount <$> (getDynamic . dyn =<< tableNamed loaded "E")) >>= (`shouldBe` 0)
      setValue' (ensembleSavedTables loaded) Map.empty
      plain <- encodeEnsemble loaded
      isZip plain `shouldBe` False
      projectFileName "saved.fsz" plain `shouldBe` "saved.fs"
      BS.isInfixOf "manifest:" plain `shouldBe` False

    it "saves a table in a load-only encoding as it was, unless it's changed" $ do
      let script = ["@config \"Configuration\"", "T : Table 1 of R", "U : Table 1 of R", "@viewer \"V\" over z", "pass"]
          yaml f = "type: \"Table 1 of ℝ\"\nsize: [3]\norigin: [0.0, 0.0]\nstep: [1.0, 1.0]\nencoding: fixed\nfile: "
                   ++ f ++ "\nbits: 8\ncomponents: 1\nranges: [[0, 10]]\n"
          utf8 = BL.fromStrict . TE.encodeUtf8 . Text.pack
          project = unlines (("format: 1" : "script: |" : map ("  " ++) script) ++ ["manifest:", "  tables:", "    T: tables/T.yaml", "    U: tables/U.yaml"])
          tFiles = [ ("tables/T.yaml", utf8 (yaml "t-data.bin")), ("tables/t-data.bin", BL.pack [0, 128, 127])
                   , ("tables/U.yaml", utf8 (yaml "U.bin")), ("tables/U.bin", BL.pack [255, 0, 0]) ]
          encodedIn bytes = case readZip bytes of
            Right entries -> [ (f, lookup f entries) | (f, _) <- tFiles ]
            Left _ -> []
          original = [ (f, Just b) | (f, b) <- tFiles ]
      Right archive <- pure (writeZip Deflated (("project.fs", utf8 project) : tFiles))
      Right ens <- parseEnsembleFromBytes "saved.fsz" (BL.toStrict archive)
      -- (as its file had it: fsrun's preview, say)
      asLoaded <- encodeEnsemble ens
      encodedIn asLoaded `shouldBe` original
      -- (loaded, and saved again, as the apps do)
      warnings <- getDynamic (ensembleSavedTables ens) >>= \saved -> ensembleTables ens >>= \ts -> applySavedTables ts saved
      warnings `shouldBe` []
      let saveAgain e = ensembleTables e >>= captureTables >>= setValue' (ensembleSavedTables e) >> encodeEnsemble e
      again <- saveAgain ens
      encodedIn again `shouldBe` original
      -- (and after an edit to the script)
      Right new <- buildEnsembleFromScript (unlines (script ++ ["color <- red"]))
      carryOverProjectState ens new
      rebuilt <- saveAgain new
      encodedIn rebuilt `shouldBe` original
      -- (changed, it's saved raw; the other's still as it was)
      Just t <- newTable RealType [3] (0, 0) (1, 1)
      _ <- writeCell RealType t [2] 5
      ensembleTables ens >>= \ts -> sequence_ [ setValue' v t | ("T", _, v) <- ts ]
      changed <- saveAgain ens
      Right entries <- pure (readZip changed)
      maybe False (BS.isInfixOf "encoding: raw" . BL.toStrict) (lookup "tables/T.yaml" entries) `shouldBe` True
      fmap BL.length (lookup "tables/T.bin" entries) `shouldBe` Just 24
      lookup "tables/U.bin" entries `shouldBe` Just (BL.pack [255, 0, 0])
      -- (and reads back)
      Right reloaded <- parseEnsembleFromBytes "saved.fsz" changed
      saved' <- getDynamic (ensembleSavedTables reloaded)
      w' <- ensembleTables reloaded >>= \ts -> applySavedTables ts saved'
      w' `shouldBe` []

    it "skips a saved table whose data isn't what its manifest says" $ do
      Right ens <- buildEnsembleFromScript (unlines
        [ "@config \"Configuration\"", "T : Table 1 of R", "@viewer \"V\" over z", "pass" ])
      Just t <- newTable RealType [4] (0, 0) (1, 1)
      ensembleTables ens >>= mapM_ (\(_, _, v) -> setValue' v t)
      ensembleTables ens >>= captureTables >>= setValue' (ensembleSavedTables ens)
      bytes <- encodeEnsemble ens
      Right loaded <- parseEnsembleFromBytes "saved.fsz" bytes
      fromFile <- getDynamic (ensembleSavedTables loaded)
      let tampered = Map.adjust (\st -> st { stData = BL.map (+ 1) (stData st) }) "T" fromFile
      warnings <- ensembleTables loaded >>= \ts -> applySavedTables ts tampered
      warnings `shouldBe` ["ignoring the saved table `T`: its data isn't what its description says (its checksum doesn't match)"]

    it "skips a saved table that no longer fits the project, with a warning" $ do
      Right old <- buildEnsembleFromScript (unlines
        [ "@config \"Configuration\"", "T : Table 1 of R", "U : Table 1 of R", "W : Table 1 of R"
        , "@viewer \"V\" over z", "pass" ])
      Right new <- buildEnsembleFromScript (unlines
        [ "@config \"Configuration\"", "T : Table 1 of Z", "W : Table 1 of R"
        , "@viewer \"V\" over z", "pass" ])
      Just t <- newTable RealType [4] (0, 0) (1, 1)
      ensembleTables old >>= mapM_ (\(_, _, v) -> setValue' v t)
      saved <- ensembleTables old >>= captureTables
      let damaged = Map.adjust (\st -> st { stSize = [5] }) "W" saved
      warnings <- ensembleTables new >>= \ts -> applySavedTables ts damaged
      warnings `shouldMatchList`
        [ "ignoring the saved table `T`: it was saved as a Table 1 of ℝ, but it's now a Table 1 of ℤ"
        , "ignoring the saved table `U`, which the project no longer has"
        , "ignoring the saved table `W`: expected 40 bytes of data for a table of size [5], but there are 32" ]

    it "counts a change to a table as a change to the project's values" $ do
      Right ens <- buildEnsembleFromScript (unlines
        [ "@config \"Configuration\"", "T : Table 1 of R", "@viewer \"V\" over z", "pass" ])
      changes <- newIORef (0 :: Int)
      stop <- watchValues ens (modifyIORef' changes (+ 1))
      Just t <- newTable RealType [4] (0, 0) (1, 1)
      ensembleTables ens >>= mapM_ (\(_, _, v) -> setValue' v t)
      readIORef changes >>= (`shouldSatisfy` (> 0))
      stop

    it "saves the configuration values that differ from the script's \
       \defaults (by value), and puts them back, along with tools' values" $ do
      let src = unlines
            [ "@config \"Configuration\""
            , "a : R as \"a\" := 1/2"
            , "b : C as \"b\" := 0"
            , "show_it : Boolean as \"Show it\" := false"
            , "@viewer \"V\" over z"
            , "pass"
            , "@tool \"T\" for \"V\""
            , "n : Z as \"n\" := 3"
            , "on click:"
            , "  pass"
            ]
          field ens owner name = do
            fs <- ensembleFields ens
            case [ f | (o, f) <- fs, o == owner, fieldName f == name ] of
              [f] -> pure f
              _ -> fail ("no field " ++ name)
      Right ens <- buildEnsembleFromScript src
      changedValues ens >>= (`shouldBe` noSavedValues)
      -- the same value written differently isn't a change
      (\f -> void (setFieldText f "0.5")) =<< field ens ProjectConfig "a"
      changedValues ens >>= (`shouldBe` noSavedValues)
      (\f -> void (setFieldText f "e^(2 pi i / 3)")) =<< field ens ProjectConfig "b"
      (\f -> void (setFieldText f "true")) =<< field ens ProjectConfig "show_it"
      (\f -> void (setFieldText f "7")) =<< field ens (ToolConfig "V" "T") "n"
      let expected = SavedValues
            (Map.fromList [("b", "e^(2 pi i / 3)"), ("show_it", "true")])
            (Map.singleton "V" (Map.singleton "T" (Map.singleton "n" "7")))
      changedValues ens >>= (`shouldBe` expected)
      -- written to the file and read back
      props <- writeSavedValues <$> changedValues ens <*> pure KM.empty
      readSavedValues props `shouldBe` Right expected
      -- and put back into a freshly built copy of the project
      Right fresh <- buildEnsembleFromScript src
      applySavedValues fresh expected >>= (`shouldBe` [])
      changedValues fresh >>= (`shouldBe` expected)
      (fieldText =<< field fresh ProjectConfig "b") >>= (`shouldBe` "e^(2 pi i / 3)")
      -- reset goes back to the script's defaults, as the script writes them
      resetValues fresh
      changedValues fresh >>= (`shouldBe` noSavedValues)
      (fieldText =<< field fresh ProjectConfig "a") >>= (`shouldBe` "1/2")

    it "starts each text field with its default as the script writes it, \
       \except text and lists, whose fields write them differently" $ do
      Right ens <- buildEnsembleFromScript $ unlines
        [ "@config \"Configuration\""
        , "a : R as \"a\" := 1/2"
        , "b : C as \"b\" := e^(2 pi i / 3)"
        , "p : R x R as \"p\" := (1, 2.5)"
        , "t : Text as \"t\" := \"hello\""
        , "xs : List of Z as \"xs\" := [1, 2, 3]"
        , "@viewer \"V\" over z\nsetup:\n  colorizer: Manual"
        , "pass"
        ]
      fields <- ensembleFields ens
      texts <- mapM (\(_, f) -> (fieldName f,) <$> fieldText f) fields
      texts `shouldBe`
        [ ("a", "1/2"), ("b", "e^(2 pi i / 3)"), ("p", "(1, 2.5)")
        , ("t", "hello"), ("xs", "1, 2, 3")
        , ("max_iters", "100"), ("escape_radius", "10"), ("vanishing_radius", "0.0001") ]

    it "reads a project file's format, and refuses a format it doesn't know" $ do
      let file fmt = BS8.pack (fmt ++ "script: |\n  @viewer \"V\" over z\n  pass\n")
          opened bytes = loadProjectBytes "p.fs" bytes >>= \case
            Left err -> pure (Left err)
            Right (Built _) -> pure (Right ())
            Right (BrokenScript _ err) -> pure (Left err)
      opened (file "") >>= (`shouldBe` Right ())
      opened (file "format: 1\n") >>= (`shouldBe` Right ())
      opened (file "format: 2\n") >>= (`shouldBe` Left "\8220p.fs\8221 was saved by a newer version of FractalStream \
                                                 \(its project format is 2, and this version reads format 1)")
      forM_ ["format: one\n", "format: 1.5\n", "format: 0\n", "format: [1]\n"] $ \fmt ->
        opened (file fmt) >>= \case
          Left err -> (fmt, "isn't a project format" `isInfixOf` err) `shouldBe` (fmt, True)
          Right () -> expectationFailure (fmt ++ ": opened")
      fmap (const ()) (checkProjectBytes (file "format: 2\n")) `shouldSatisfy` either (const True) (const False)
      fmap (const ()) (projectScript (file "format: 2\n")) `shouldSatisfy` either (const True) (const False)
      fmap (const ()) (readProjectMetadata (file "format: 2\n")) `shouldSatisfy` either (const True) (const False)
      -- (written back with the format this version writes, once)
      rewriteProjectFile id id (file "format: 1\n")
        `shouldBe` Right "format: 1\nscript: |\n  @viewer \"V\" over z\n  pass\n"
      rewriteProjectFile id id (file "")
        `shouldBe` Right "format: 1\nscript: |\n  @viewer \"V\" over z\n  pass\n"

    it "loads a project whose script doesn't build, keeping its file's \
       \other keys, and puts its saved values in place once it's fixed" $ do
      let file script = BS8.pack $ unlines
            [ "script: |"
            , "  @config \"Configuration\""
            , "  a : R as \"a\" := 1"
            , "  @viewer \"V\" over z"
            , "  " ++ script
            , "metadata:"
            , "  title: Kept"
            , "values:"
            , "  config:"
            , "    a: \"5\""
            ]
      loadProjectBytes "broken.fs" (file "letz x = 1") >>= \case
        Right (BrokenScript ens err) -> do
          err `shouldContain` "letz"
          ensembleBuilt ens `shouldBe` False
          getDynamic (ensembleSourceScript ens) >>= (`shouldContain` "letz x = 1")
          mdTitle <$> getDynamic (ensembleMetadata ens) >>= (`shouldBe` Just "Kept")
          KM.keys <$> getDynamic (ensembleFrontendProperties ens) >>= (`shouldBe` ["values"])
          -- fixed and rebuilt: the file's saved value goes in
          Right fixed <- buildEnsembleFromScript
            "@config \"Configuration\"\na : R as \"a\" := 1\n@viewer \"V\" over z\npass\n"
          carryOverProjectState ens fixed
          changedValues fixed >>= (`shouldBe` SavedValues (Map.singleton "a" "5") Map.empty)
        Right (Built _) -> expectationFailure "expected the script not to build"
        Left err -> expectationFailure err
      loadProjectBytes "fine.fs" (file "pass") >>= \case
        Right (Built ens) -> ensembleBuilt ens `shouldBe` True
        _ -> expectationFailure "expected the project to build"
      loadProjectBytes "junk.fs" "script: [unclosed\n" >>= \case
        Left _ -> pure ()
        Right _ -> expectationFailure "expected a file that isn't valid YAML to be an error"

    it "reports saved values it can't put back, and leaves those fields alone" $ do


      Right ens <- buildEnsembleFromScript
        "@config \"Configuration\"\na : R as \"a\" := 1\n@viewer \"V\" over z\npass\n"
      warnings <- applySavedValues ens
        (SavedValues (Map.fromList [("a", "not a number"), ("gone", "1")]) Map.empty)
      length warnings `shouldBe` 2
      changedValues ens >>= (`shouldBe` noSavedValues)

    it "carries changed configuration values over to a rebuilt project, \
       \leaving untouched ones to the edited script's defaults" $ do
      let script defaultB = "@config \"Configuration\"\na : R as \"a\" := 1\nb : R as \"b\" := "
                            ++ defaultB ++ "\n@viewer \"V\" over z\npass\n"
      Right old <- buildEnsembleFromScript (script "2")
      fs <- ensembleFields old
      forM_ [ f | (ProjectConfig, f) <- fs, fieldName f == "a" ] $ \f -> void (setFieldText f "10")
      Right new <- buildEnsembleFromScript (script "3")
      carryOverProjectState old new
      changedValues new >>= (`shouldBe` SavedValues (Map.singleton "a" "10") Map.empty)
      newFields <- ensembleFields new
      forM_ [ f | (ProjectConfig, f) <- newFields, fieldName f == "b" ] $ \f ->
        fieldText f >>= (`shouldBe` "3")



    it "gives viewers default window geometry, staggering each one's \

       \position 30 pixels further than the last" $
      shouldBuild [r|
@viewer "A"
pass

@viewer "B"
pass

@viewer "C"
pass
|] $ \ens -> do
        viewers <- getDynamic (ensembleViewers ens)
        positions <- mapM (getDynamic . cvPosition) viewers
        positions `shouldBe` map Dimensions [(100, 100), (130, 130), (160, 160)]
        sizes <- mapM (getDynamic . cvSize) viewers
        sizes `shouldBe` replicate 3 (Dimensions (600, 600))
        resizable <- mapM (getDynamic . cvCanResize) viewers
        resizable `shouldBe` replicate 3 True

    it "rejects a tool targeting an unknown viewer" $
      [r|
@viewer "A" over z
pass

@tool "T" for "B"
on refresh:
  pass
|] `shouldFailWith` "targets an unknown viewer `B`"

    it "rejects a tool with no `for=` when there's more than one viewer" $
      [r|
@viewer "A" over z
pass

@viewer "B" over z
pass

@tool "T"
on refresh:
  pass
|] `shouldFailWith` "doesn't say which viewer it's for"

    it "rejects two viewers sharing a title" $
      [r|
@viewer "A" over z
pass

@viewer "A" over w
pass
|] `shouldFailWith` "share the title `A`"

    it "rejects a config declaration whose default doesn't match its type" $
      [r|
@config "C"
foo : Z := "hello"
|] `shouldFailWith` "doesn't match its declared type"

    it "rejects an out-of-range choice index" $
      [r|
@config "C"
foo : Z as "Pick" choice {"a", "b"} := 5

@viewer "V" over z
pass
|] `shouldFailWith` "out of range"

    it "rejects a viewer body that references an undeclared variable" $
      [r|
@viewer "V" over z
w <- w + 1
|] `shouldFailWith` "No variable named"

  describe "a viewer's show_if=" $ do

    let pickC = [r|
@config "Parameters"
C : C := 0
selected_C : Bool := false

@viewer "Mandelbrot set" over C
z := 0
iterate z -> z^2 + C until z escapes

@viewer "Julia set"
setup:
  show if: selected_C
iterate z -> z^2 + C until z escapes

@tool "Pick C" for "Mandelbrot set"
on click:
  C <- click
  selected_C <- true
|]

    it "hides a viewer until it holds, following the configuration" $
      shouldBuild pickC $ \ens -> do
        viewers <- getDynamic (ensembleViewers ens)
        titled <- mapM (\cv -> (\t -> (either (const "") id t, cv)) <$> getDynamic (cvTitle cv)) viewers
        let visibleOf name = maybe (pure Nothing) (fmap Just . getDynamic . cvVisible) (lookup name titled)
        visibleOf "Mandelbrot set" >>= (`shouldBe` Just True)
        visibleOf "Julia set" >>= (`shouldBe` Just False)
        fields <- ensembleFields ens
        case [ f | (_, f) <- fields, fieldName f == "selected_C" ] of
          [selected] -> do
            setFieldText selected "true" >>= (`shouldBe` Right ())
            visibleOf "Julia set" >>= (`shouldBe` Just True)
            setFieldText selected "false" >>= (`shouldBe` Right ())
            visibleOf "Julia set" >>= (`shouldBe` Just False)
          other -> expectationFailure ("expected one selected_C field, got " ++ show (length other))

    it "is an expression over the configuration" $
      shouldBuild [r|
@config "Parameters"
n : Z := 3
show_julia : Bool := true

@viewer "V"
setup:
  show if: show_julia and max(n, 2) > 2
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        getDynamic (cvVisible viewer) >>= (`shouldBe` True)

    it "can say a value escapes, or vanishes" $
      shouldBuild [r|
@config "Parameters"
c : C := 100

@viewer "V"
setup:
  show if: c escapes and not (c vanishes)
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        getDynamic (cvVisible viewer) >>= (`shouldBe` True)

    it "must be a truth value, over the configuration's values only" $ do
      [r|
@config "Parameters"
n : Z := 3

@viewer "V"
setup:
  show if: n
pass
|] `shouldFailWith` "must be a truth value"
      [r|
@viewer "V"
setup:
  show if: nope
pass
|] `shouldFailWith` "show if:"
      -- (the viewer's own variable has no value outside a pixel)
      [r|
@viewer "V"
setup:
  show if: |z| < 1
pass
|] `shouldFailWith` "show if:"

    it "can use @common's values and one-line functions, following the configuration" $
      shouldBuild [r|
@config "Parameters"
n : Z := 3

@common
threshold := 2
big(k) := k > threshold

@viewer "V"
setup:
  show if: big(n)
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        getDynamic (cvVisible viewer) >>= (`shouldBe` True)
        fields <- ensembleFields ens
        case [ f | (_, f) <- fields, fieldName f == "n" ] of
          [nField] -> do
            setFieldText nField "1" >>= (`shouldBe` Right ())
            getDynamic (cvVisible viewer) >>= (`shouldBe` False)
          other -> expectationFailure ("expected one n field, got " ++ show (length other))

    it "can't use @common's functions with a body" $
      [r|
@config "Parameters"
n : Z := 3

@common
function big(k):
  big <- k > 2

@viewer "V"
setup:
  show if: big(n)
pass
|] `shouldFailWith` "one-line functions"

  describe "a viewer's lattice=" $ do

    it "follows the configuration's values: lattice=τ is ℤ + τℤ" $
      shouldBuild [r|
@config "Lattice"
τ : C := 0.5 + 1.5 i

@viewer "Torus" modulo the lattice τ
(m, n) := cell
color <- if side_distance < pixel_size then black else rgb(m / 4, n / 4, 0.5)
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        case cvLattice viewer of
          Nothing -> expectationFailure "expected a lattice"
          Just ld -> do
            getDynamic ld >>= (`shouldBe` Just (Lattice 1 (0.5 :+ 1.5) 0))
            fields <- ensembleFields ens
            case [ f | (_, f) <- fields, fieldName f == "τ" ] of
              [tau] -> do
                setFieldText tau "2 i" >>= (`shouldBe` Right ())
                getDynamic ld >>= (`shouldBe` Just (Lattice 1 (0 :+ 2) 0))
              other -> expectationFailure ("expected one τ field, got " ++ show (length other))

    it "takes a pair of periods, and a center" $
      shouldBuild [r|
@viewer "Torus" modulo the lattice (2, 1 + i) centered at (0.5 i)
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        traverse getDynamic (cvLattice viewer) >>= (`shouldBe` Just (Just (Lattice 2 (1 :+ 1) (0 :+ 0.5))))

    it "takes a pair of vectors in a real viewer" $
      shouldBuild [r|
@viewer "Square torus" over (x, y) modulo the lattice ((1, 0), (0, 1))
color <- if side_distance < pixel_width then black else rgb(x + 0.5, y + 0.5, 0.5)
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        traverse getDynamic (cvLattice viewer) >>= (`shouldBe` Just (Just (Lattice 1 (0 :+ 1) 0)))

    it "is only for viewers of the plane, and only uses the configuration's values" $ do
      [r|
@viewer "V" on the sphere modulo the lattice i
pass
|] `shouldFailWith` "only a viewer of the plane"
      [r|
@viewer "V" over (x, y) modulo the lattice i
pass
|] `shouldFailWith` "pair of vectors"
      [r|
@viewer "V" centered at 0
pass
|] `shouldFailWith` "comes with one of those"
      [r|
@viewer "V" modulo the lattice nope
pass
|] `shouldFailWith` "modulo the lattice"

  describe "a viewer's tiled=" $ do

    it "starts a viewer with a lattice or a group showing all of its tiles, or only its domain" $ do
      shouldBuild [r|
@viewer "Torus" modulo the lattice i
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        traverse getDynamic (cvTiledV viewer) >>= (`shouldBe` Just True)
      shouldBuild [r|
@viewer "Torus" modulo the lattice i
setup:
  tiled: false
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        traverse getDynamic (cvTiledV viewer) >>= (`shouldBe` Just False)
      shouldBuild [r|
@viewer "Modular" on the half-plane modulo the modular group
setup:
  tiled: false
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        traverse getDynamic (cvTiledV viewer) >>= (`shouldBe` Just False)
      shouldBuild [r|
@viewer "Plain"
pass
|] $ \ens -> do
        [viewer] <- getDynamic (ensembleViewers ens)
        isNothing (cvTiledV viewer) `shouldBe` True

    it "is only for a viewer with a lattice or a group, and is true or false" $ do
      [r|
@viewer "V"
setup:
  tiled: false
pass
|] `shouldFailWith` "needs a `modulo the lattice` or a `modulo the group`"
      [r|
@viewer "V" modulo the lattice i
setup:
  tiled: maybe
pass
|] `shouldFailWith` "`true` or `false`"

  describe "folding by a lattice" $
    it "folds a point into the parallelogram about its center" $ do
      let lat = Lattice 1 (0.3 :+ 1.1) 0
          (x, y) = foldLatticePoint lat (2.1, 0.4)
      (abs (x - 0.1) < 1e-12, abs (y - 0.4) < 1e-12) `shouldBe` (True, True)

  describe "checkScript" $ do

    let checkFailsWith :: String -> String -> Expectation
        checkFailsWith src needle = case checkScript src of
          Left (_, err) -> err `shouldSatisfy` isInfixOf needle
          Right ()       -> expectationFailure "expected checkScript to reject this, but it accepted it"

        checkAccepts :: String -> Expectation
        checkAccepts src = case checkScript src of
          Left (_, err) -> expectationFailure ("expected checkScript to accept this, got: " ++ err)
          Right ()       -> pure ()

        -- Regression guard against 'checkScript' and 'buildEnsembleFromScript'
        -- drifting apart (see 'checkConfigDecl's doc comment): a script this
        -- asserts both accept, or both reject the same way, independently of
        -- the live-editor-specific assertions above.
        agree :: String -> Expectation
        agree src = do
          built <- build src
          case (checkScript src, built) of
            (Right (), Right _)   -> pure ()
            (Left (_, cErr), Left bErr) ->
              bErr `shouldSatisfy` isInfixOf cErr
            (Right (), Left bErr) ->
              expectationFailure ("checkScript accepted, but buildEnsembleFromScript rejected: " ++ bErr)
            (Left (_, cErr), Right _) ->
              expectationFailure ("checkScript rejected (" ++ cErr ++ "), but buildEnsembleFromScript accepted")

    it "lets a function use @config, @common and the viewer's names, but not the stanza's own variables" $ do
      checkAccepts (unlines
        [ "@config \"P\""
        , "C : C := 0.25"
        , ""
        , "@common"
        , "k := 2"
        , "f(w) := w^2 + C + k"
        , "function g(w):"
        , "  t := f(w)"
        , "  g <- |t| + re z"
        , ""
        , "@viewer \"V\""
        , "y := g(z)"
        , "color <- if y > 3 then red else blue" ])
      checkFailsWith (unlines
        [ "@viewer \"V\""
        , "k := 2"
        , "f(w) := w + k"
        , "y := f(z)"
        , "color <- if |y| > 3 then red else blue" ])
        "`k` is a variable of this stanza's own code, so the function `f` can't use it"
      checkFailsWith (unlines
        [ "@viewer \"V\""
        , "k := 2"
        , "function g(w):"
        , "  g <- w + k"
        , "color <- red" ])
        "`k` is a variable of this stanza's own code, so the function `g` can't use it"

    it "takes a built-in's name for the script's own in the stanza that \
       \defines it, and everywhere for @config and @common names" $ do
      -- a tool's own `sin` is its variable; the viewer still has the built-in
      checkAccepts (unlines
        [ "@viewer \"V\""
        , "color <- if sin(re z) > 0 then red else blue"
        , ""
        , "@tool \"T\" for \"V\""
        , "sin : R as \"sin\" := 1"
        , "on click:"
        , "  sin <- sin + 1" ])
      -- a configuration value named like a color wheel, used in a viewer
      checkAccepts (unlines
        [ "@config \"P\""
        , "fall : R := 0.5"
        , ""
        , "@viewer \"V\""
        , "color <- rainbow(fall)" ])
      -- a @common definition named like a built-in
      checkAccepts (unlines
        [ "@common"
        , "max(a, b) := if a > b then a else b"
        , "red := 0.25"
        , ""
        , "@viewer \"V\""
        , "color <- rainbow(max(red, re z))" ])
      -- and in the stanza that defines it, the name isn't the built-in
      checkFailsWith (unlines
        [ "@viewer \"V\""
        , "red := 0.5"
        , "color <- red" ]) "red (this script's own variable here, not the built-in) is a real number"

    it "accepts a simple, valid single-viewer script" $
      checkAccepts [r|
@viewer "Mandelbrot Set" over C
z : C := 0
iterate z -> z^2 + C until z escapes
color <- if stuck then black else rainbow(iterations / 20)
|]

    it "catches a viewer body referencing an undeclared variable, live, \
       \without building an Ensemble" $
      checkFailsWith [r|
@viewer "V" over z
w <- w + 1
|] "No variable named"

    it "catches a viewer body referencing a misspelled `@config` variable" $
      checkFailsWith [r|
@config "C"
radius : R := 2

@viewer "V" over z
color <- if |z| > raduis then black else white
|] "No variable named"

    it "accepts a viewer body that correctly references a `@config` variable" $
      checkAccepts [r|
@config "C"
radius : R := 2

@viewer "V" over z
color <- if |z| > radius then black else white
|]

    it "catches a `@config` declaration whose default doesn't match its type" $
      checkFailsWith [r|
@config "C"
foo : Z := "hello"
|] "doesn't match its declared type"

    it "catches an out-of-range choice index" $
      checkFailsWith [r|
@config "C"
foo : Z as "Pick" choice {"a", "b"} := 5

@viewer "V" over z
pass
|] "out of range"

    it "still catches cross-stanza errors (unchanged from before this was extended)" $ do
      checkFailsWith [r|
@viewer "A" over z
pass

@tool "T" for "B"
on refresh:
  pass
|] "targets an unknown viewer `B`"
      checkFailsWith [r|
@viewer "A" over z
pass

@viewer "A" over w
pass
|] "share the title `A`"

    it "agrees with buildEnsembleFromScript on acceptance/rejection, across a \
       \mix of valid and invalid scripts" $ do
      agree [r|
@viewer "Mandelbrot Set" over C
z : C := 0
iterate z -> z^2 + C until z escapes
|]
      agree [r|
@config "C"
radius : R := 2

@viewer "V" over z
color <- if |z| > radius then black else white
|]
      agree [r|
@viewer "V" over z
w <- w + 1
|]
      agree [r|
@config "C"
foo : Z := "hello"
|]
      agree [r|
@config "C"
foo : Z as "Pick" choice {"a", "b"} := 5

@viewer "V" over z
pass
|]
      agree [r|
@common
f(z) := z^2 + C

@viewer "Mandelbrot" over C
z : C := 0
iterate z -> f(z) until z escapes
|]

    it "catches a tool body referencing an undeclared variable" $
      checkFailsWith [r|
@viewer "V" over z
pass

@tool "T" for "V"
on click:
  draw point at badvar
|] "No variable named"

    it "accepts a tool body that correctly references a `@config` variable" $
      checkAccepts [r|
@config "C"
center : C := 0

@viewer "V" over z
pass

@tool "T" for "V"
on click:
  draw point at center
|]

    it "accepts a tool body that references the tool's own declaration" $
      checkAccepts [r|
@viewer "V" over z
pass

@tool "T" for "V"
center : C := 0
on click:
  draw point at center
|]

    it "catches a tool's own declaration sharing a name with the ensemble's \
       \`@config`, the same as `buildToolContext`'s own combining would at \
       \runtime" $
      checkFailsWith [r|
@config "C"
center : C := 0

@viewer "V" over z
pass

@tool "T" for "V"
center : C := 1
on click:
  draw point at center
|] "is defined twice"

    it "catches a tool error at build time, not only when the tool is first used" $
      agree [r|
@viewer "V" over z
pass

@tool "T" for "V"
on click:
  draw point at badvar
|]

  describe "@common stanzas" $ do

    let accepts :: String -> Expectation
        accepts src = case checkScript src of
          Left (_, err) -> expectationFailure ("expected checkScript to accept this, got: " ++ err)
          Right ()       -> pure ()

        rejects :: String -> String -> Expectation
        rejects src needle = case checkScript src of
          Left (_, err) -> err `shouldSatisfy` isInfixOf needle
          Right ()       -> expectationFailure "expected checkScript to reject this, but it accepted it"

        viewerCode :: String -> IO String
        viewerCode src = build src >>= \case
          Left err -> fail ("expected success, got error: " ++ err)
          Right ens -> do
            [viewer] <- getDynamic (ensembleViewers ens)
            getDynamic (cvCode viewer) >>= \case
              Left (_, err) -> fail ("expected the viewer's code to build, got: " ++ err)
              Right (SomeViewerWithContext _ code mprefix) -> pure (foldMap pprintCode mprefix ++ pprintCode code)

    it "makes its definitions available to viewers and tools" $ do
      let src = [r|
@config "Configuration"
a : C as "a =" := 1

@common
f(z) := z^3 - a
step := 1

@viewer "V" over z
iterate z -> z - step * f(z) / f'(z) until f(z) vanishes

@tool "T" for "V"
on click:
  z := click
  z <- z - step * f(z) / f'(z)
|]
      accepts src
      code <- viewerCode src
      code `shouldSatisfy` isInfixOf "let `step` = 1"

    it "can come after the stanzas that use it, and can be split up" $
      accepts [r|
@viewer "V" over z
color <- if g(z) < 1 then black else white

@common
f(z) := |z|

@common
g(w) := f(w) / 2
|]

    it "is typechecked where it is used" $
      rejects [r|
@common
k := 2

@viewer "V" over z
pass

@tool "T" for "V"
k : Z as "k" := 1
on click:
  k <- k + 1
|] "The variable k is already defined"

    it "only includes the definitions a script uses" $ do
      -- `g` mentions the viewer's `z`, which a tool's handlers can't
      -- see (a handler names the point it's given `click`); they don't
      -- use `g`.
      accepts [r|
@common
g(w) := w + z
c := 2

@viewer "V" over z
color <- if |g(z)| < c then black else white

@tool "T" for "V"
on refresh:
  erase
on click:
  draw point at click
|]
      -- ...but a script that does use it still gets the error
      rejects [r|
@common
g(w) := w + z

@viewer "V" over z
pass

@tool "T" for "V"
on refresh:
  draw point at g(1)
|] "No variable named z"

    it "includes definitions used through other definitions" $ do
      code <- viewerCode [r|
@common
a := 3
unused := 4
f(t) := a t
g(t) := f(t) + 1

@viewer "V" over z
color <- if |g(z)| < 1 then black else white
|]
      code `shouldSatisfy` isInfixOf "let `a` = 3"
      code `shouldNotSatisfy` isInfixOf "unused"

    it "can only contain declarations and function definitions" $ do
      rejects [r|
@common
erase

@viewer "V" over z
pass
|] "can only contain variable declarations"
      rejects [r|
@common
f(z) := z
color <- black

@viewer "V" over z
pass
|] "can only contain variable declarations"

    it "takes no attributes" $
      rejects [r|
@common bogus=1
f(z) := z

@viewer "V" over z
pass
|] "bogus"

    it "can define code for viewers and tools to run" $ do
      let src = [r|
@common
define shade(c):
  if stuck:
    color <- black
  else:
    color <- blend(iterations / 20, dark c, light c)
define trace:
  erase
  repeat up to 10 times:
    draw point at z
    z <- z^2 + 0.25
  until z escapes

@viewer "V" over z
iterate z -> z^2 + 0.25 until z escapes
run shade(blue)

@tool "T" for "V"
on click:
  z := click
  run trace
|]
      accepts src
      code <- viewerCode src
      code `shouldSatisfy` isInfixOf "blend("
      -- `trace` uses drawing commands, but only the tool runs it
      code `shouldNotSatisfy` isInfixOf "point"

-- | Write a project file's text to a temporary file, run an action on
-- its path, and remove it again.
withProjectFile :: String -> (FilePath -> IO a) -> IO a
withProjectFile contents action = do
  dir <- getTemporaryDirectory
  let path = dir </> "fractalstream-ensemble-build-test.fs"
  writeFile path contents
  result <- action path
  removeFile path
  pure result

-- | A layout's leaves (not its rows, columns, panels and tabs), in order.
layoutLeaves :: Layout -> IO [Layout]
layoutLeaves = \case
  Vertical xs -> getDynamic xs >>= fmap concat . mapM layoutLeaves
  Horizontal xs -> getDynamic xs >>= fmap concat . mapM layoutLeaves
  Panel _ lo -> getDynamic lo >>= layoutLeaves
  Tabbed ts -> getDynamic ts >>= fmap concat . mapM (getDynamic . tiBody >=> layoutLeaves)
  leaf -> pure [leaf]

-- | A layout's text boxes' values (as their text), in order; but not the
-- implicit iteration settings'.
textBoxes :: Layout -> IO [Variable String]
textBoxes lo = layoutLeaves lo <&> \ls ->
  [ source v | TextBox _ UIVariable{exprValue = v} <- ls ]
