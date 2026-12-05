{-# language AllowAmbiguousTypes #-}
-- | Tables (@Table 2 of R@ and so on): their type, declaring them in
-- @\@config@, and reading their elements with @T \@ (j, k)@.
module Language.TableSpec (spec) where

import Test.Hspec

import FractalStream.Prelude

import Language.Type
import Language.Value
import Language.Value.Evaluator
import Language.Table
import Actor.Ensemble (buildEnsembleFromScript)
import qualified Language.Value.Parser as P
import qualified Control.Exception as E
import Data.List (isInfixOf)
import Data.IORef
import qualified Data.ByteString as BS
import Data.Color (rgbToColor)
import Language.Code.Parser (parseCode, noCommonDefs)
import Language.Code.InterpretIO (interpretToIO)
import Language.Draw (DrawHandler(..))
import Language.Parser (ppFullError)

type TEnv = '[ '("T", 'TableT 2 'RealT) ]

tableType2R :: TypeProxy ('TableT 2 'RealT)
tableType2R = TableType natSing RealType

parseIn :: forall t. TypeProxy t -> String -> Either String (Value '(TEnv, t))
parseIn ty src = withEnvironment env $ withKnownType ty $
  first (`P.ppFullError` src) (P.parseValue src)
  where env = declare @"T" tableType2R endOfDecls

-- | A 3 x 2 table whose cell (j, k) holds 10 k + j.
sample :: IO Table
sample = do
  Just t <- newTable RealType [3, 2] (0, 0) (1, 1)
  forM_ [1 .. 3] $ \j -> forM_ [1 .. 2] $ \k ->
    writeCell RealType t [j, k] (fromIntegral (10 * k + j))
  pure t

evalIn :: Table -> TypeProxy t -> String -> IO (HaskellType t)
evalIn t ty src = case parseIn ty src of
  Left err -> fail err
  Right v -> E.evaluate (evaluate v (Bind (Proxy @"T") tableType2R t EmptyContext))

builds :: String -> IO (Either String ())
builds src = buildEnsembleFromScript src <&> either (Left . snd) (const (Right ()))

spec :: Spec
spec = readSpec >> writeSpec >> layerSpec >> tupleSpec >> packSpec

readSpec :: Spec
readSpec = describe "tables" $ do

  it "read the element at a column and row" $ do
    t <- sample
    evalIn t RealType "T @ (2, 1)" `shouldReturn` 12
    evalIn t RealType "T @ (3, 2) + 1" `shouldReturn` 24
    evalIn t RealType "T @ (1, 1 + 1)" `shouldReturn` 21

  it "start out filled with zeros" $ do
    Just t <- newTable ComplexType [2, 2] (0, 0) (1, 1)
    readCell ComplexType t [2, 2] `shouldBe` Just 0

  it "lay out the first index fastest" $ do
    t <- sample
    cellOffset t [2, 1] `shouldBe` Just 1
    cellOffset t [1, 2] `shouldBe` Just 3
    cellOffset t [4, 1] `shouldBe` Nothing
    cellOffset t [1, 0] `shouldBe` Nothing

  it "fail to read out of range" $ do
    t <- sample
    evalIn t RealType "T @ (4, 1)" `shouldThrow` anyErrorCall

  it "need one index per dimension, as a tuple" $ do
    parseIn RealType "T @ 1" `shouldSatisfy` isLeft
    parseIn RealType "T @ (1, 2, 3)" `shouldSatisfy` isLeft

  it "can't be indexed cyclically" $
    parseIn RealType "T @@ (1, 1)" `shouldSatisfy` isLeft

  -- (the sample's cell (j, k) is centered on (j - 1) - (k - 1) i)
  it "tell whether a point is on them" $ do
    t <- sample
    evalIn t BooleanType "(1 - i) in T" `shouldReturn` True
    evalIn t BooleanType "(0.4 + 0.4 i) in T" `shouldReturn` True
    evalIn t BooleanType "(5 + 0 i) in T" `shouldReturn` False
    evalIn t BooleanType "(1 + 2 i) in T" `shouldReturn` False

  it "give the cell a point is in, on the table or not" $ do
    t <- sample
    evalIn t (Pair2Type IntegerType IntegerType) "table_cell(T, 2 - i)" `shouldReturn` Pair2 3 (2)
    evalIn t (Pair2Type IntegerType IntegerType) "table_cell(T, 5 + 3 i)" `shouldReturn` Pair2 6 (-2)

  -- (the sample covers -1/2 ≤ x ≤ 5/2 and -3/2 ≤ y ≤ 1/2)
  it "take a point between two cells as in the second, but cover their edges" $ do
    t <- sample
    let cell = evalIn t (Pair2Type IntegerType IntegerType)
    -- between cells: the one to the right, or below (a pixel's top left
    -- corner, where a viewer samples it)
    cell "table_cell(T, 0.5 - 0.5 i)" `shouldReturn` Pair2 2 (2)
    -- the left and top edges
    cell "table_cell(T, -0.5 + 0.5 i)" `shouldReturn` Pair2 1 (1)
    -- the right and bottom edges: the last cells, not past them
    cell "table_cell(T, 2.5 - 1.5 i)" `shouldReturn` Pair2 3 (2)
    evalIn t RealType "T @ point (2.5 - 1.5 i)" `shouldReturn` 23
    evalIn t BooleanType "(2.5 - 1.5 i) in T" `shouldReturn` True
    -- and beyond them, off the table
    cell "table_cell(T, 2.6 - 1.6 i)" `shouldReturn` Pair2 4 (3)
    evalIn t BooleanType "(2.6 + 0 i) in T" `shouldReturn` False
    evalIn t BooleanType "(-0.6 + 0 i) in T" `shouldReturn` False

  it "give the point at the center of a cell" $ do
    t <- sample
    evalIn t ComplexType "table_point(T, (3, 2))" `shouldReturn` (2 :+ (-1))
    evalIn t ComplexType "table_point(T, (0, 0))" `shouldReturn` ((-1) :+ 1)

  it "look a point up, or give a fallback for a point off the table" $ do
    t <- sample
    evalIn t RealType "T @ point (2 - i) else 0" `shouldReturn` 23
    evalIn t RealType "T @ point (9 + 0 i) else -1" `shouldReturn` (-1)
    -- (binding like `@`: the fallback is a single operand)
    evalIn t RealType "T @ point (9 + 0 i) else 0 + 1" `shouldReturn` 1
    -- (and an if/then/else with a lookup in it is just that)
    evalIn t RealType "if true then T @ point (2 - i) else 0" `shouldReturn` 23

  it "take a pair of real numbers (x, y) as the point x + y i, as a real viewer's" $ do
    t <- sample
    evalIn t BooleanType "(1, -1) in T" `shouldReturn` True
    evalIn t BooleanType "(1.0, 2) in T" `shouldReturn` False
    evalIn t (Pair2Type IntegerType IntegerType) "table_cell(T, (2, -1))" `shouldReturn` Pair2 3 (2)
    evalIn t RealType "T @ point (2, -1)" `shouldReturn` 23
    evalIn t RealType "T @ point (9.0, 0.0) else -1" `shouldReturn` (-1)
    t0 <- frozenSample
    (_, x) <- run t0 "T @ point (2.2, -0.9) <- 7\nx <- T @ (3, 2)"
    x `shouldBe` 7
    Just t1 <- newTable RealType [0, 0] (0, 0) (1, 1)
    (t2, _) <- run t1 "reset T to (3, 2) from (-1.5, 1) to (1.5, -1) filled with 7\nx <- 0"
    readCell RealType t2 [1, 1] `shouldBe` Just 7
    tableOrigin t2 `shouldBe` (-1, 0.5)

  it "have points only in two dimensions" $ do
    parseIn BooleanType "1 in 2" `shouldSatisfy` isLeft
    parseIn (Pair2Type IntegerType IntegerType) "table_cell(1, 0)" `shouldSatisfy` isLeft
    parseIn ComplexType "table_point(T, 1)" `shouldSatisfy` isLeft

  it "are declared in @config with no default" $ do
    let viewer = "\n@viewer \"V\"\ncolor <- if re(T @ (1, 1)) > 0 then red else blue\n"
    builds ("@config \"P\"\nT : Table 2 of C\n" ++ viewer) `shouldReturn` Right ()
    builds ("@config \"P\"\nT : Table 2 of C := 0\n" ++ viewer)
      >>= (`shouldSatisfy` either ("can't have a default value" `isInfixOf`) (const False))
    builds ("@config \"P\"\nx : C\n" ++ "\n@viewer \"V\"\ncolor <- red\n")
      >>= (`shouldSatisfy` either ("needs a default value" `isInfixOf`) (const False))

  it "hold only numbers, truth values, colors, and tuples of them" $ do
    let viewer = "\n@viewer \"V\"\ncolor <- red\n"
    builds ("@config \"P\"\nT : Table 1 of Color\n" ++ viewer) `shouldReturn` Right ()
    builds ("@config \"P\"\nT : Table 2 of C x Z\n" ++ viewer) `shouldReturn` Right ()
    builds ("@config \"P\"\nT : Table 2 of (C x (Boolean x Color))\n" ++ viewer) `shouldReturn` Right ()
    builds ("@config \"P\"\nT : Table 1 of Text\n" ++ viewer) >>= (`shouldSatisfy` isLeft)
    builds ("@config \"P\"\nT : Table 1 of C x Text\n" ++ viewer) >>= (`shouldSatisfy` isLeft)
    builds ("@config \"P\"\nT : Table 1 of List of C\n" ++ viewer) >>= (`shouldSatisfy` isLeft)

-- | Run some code with a 2-dimensional real table `T` and a real `x`,
-- giving back their final values.
run :: Table -> String -> IO (Table, Double)
run t src = do
  tRef <- newIORef t
  xRef <- newIORef 0
  let refs = Bind (Proxy @"T") tableType2R tRef $ Bind (Proxy @"x") RealType xRef EmptyContext
  code <- either (fail . (`ppFullError` src)) pure (parseCode (envProxy Proxy) noCommonDefs src)
  _ <- execStateT (interpretToIO (DrawHandler (const (pure ()))) code) refs
  (,) <$> readIORef tRef <*> readIORef xRef

-- | 'run' failing to build its code, with this in its message.
failsSaying :: String -> Selector E.IOException
failsSaying needle e = needle `isInfixOf` show e

frozenSample :: IO Table
frozenSample = do { t <- sample; freezeTable t; pure t }

writeSpec :: Spec
writeSpec = describe "tables, in a tool" $ do

  it "are reset to a size and corners, and written cell by cell" $ do
    Just t0 <- newTable RealType [0, 0] (0, 0) (1, 1)
    (t, x) <- run t0 (unlines
      [ "reset T to (3, 2) from -3/2 + i to 3/2 - i"
      , "T @ (2, 1) <- 5"
      , "x <- T @ (2, 1) + T @ (1, 1)" ])
    tableDims t `shouldBe` [3, 2]
    x `shouldBe` 5
    -- cells are 1 wide and 1 high, and (1, 1) is centered at -1 + i/2
    tableOrigin t `shouldBe` (-1, 0.5)
    tableStep t `shouldBe` (1, 1)

  it "can be filled with a value when they're reset" $ do
    Just t0 <- newTable RealType [0, 0] (0, 0) (1, 1)
    (t, x) <- run t0 (unlines
      [ "reset T to (3, 2) from -3/2 + i to 3/2 - i filled with 7"
      , "T @ (2, 1) <- 5"
      , "x <- T @ (2, 1) + T @ (3, 2)" ])
    x `shouldBe` 12
    readCell RealType t [1, 1] `shouldBe` Just 7

  it "have a shape that's a constant to diff, even written from what it's by" $ do
    t0 <- sample
    -- (T's cells are written from w, but where they are doesn't change)
    (_, x) <- run t0 "w := 2.0\nT @ (1, 1) <- w\np := table_point(T, (2, 1))\nv := w^2 + re(p)\nx <- diff(v, w)"
    x `shouldBe` 4

  it "are written and read at the cell nearest a point" $ do
    t0 <- frozenSample
    (_, x) <- run t0 "T @ point (2.2 - 0.9i) <- 7\nx <- T @ (3, 2) + T @ point (0.1 - 0.1i)"
    -- (sample's origin is 0 and its cells are 1 wide, rows going down)
    x `shouldBe` 7 + 11
    run t0 "T @ point (9 + 0i) <- 7" `shouldThrow` anyErrorCall

  it "copy a table a viewer may be reading before writing it" $ do
    t0 <- frozenSample
    (t, x) <- run t0 "T @ (1, 1) <- 9\nx <- T @ (1, 1)"
    x `shouldBe` 9
    readCell RealType t0 [1, 1] `shouldBe` Just 11
    tableBuffer t `shouldNotBe` tableBuffer t0

  it "write a table the tool made itself in place" $ do
    t0 <- sample
    (t, _) <- run t0 "T @ (1, 1) <- 9"
    tableBuffer t `shouldBe` tableBuffer t0

  it "can't be copied into a variable" $ do
    t0 <- sample
    run t0 "U := T\nT @ (1, 1) <- 9\nx <- U @ (1, 1)"
      `shouldThrow` failsSaying "A table can't be copied into a variable: use the table itself."

  it "go to a code block as an `&` parameter: the table itself, written in place" $ do
    t0 <- sample
    (t, x) <- run t0 "define put(&A, v):\n  A @ (1, 1) <- v\nrun put(T, 9)\nrun put(T, 8)\nx <- T @ (1, 1)"
    x `shouldBe` 8
    readCell RealType t [1, 1] `shouldBe` Just 8
    -- (not frozen by being passed, so not copied when written)
    tableBuffer t `shouldBe` tableBuffer t0

  it "go to a function as an `&` parameter" $ do
    t0 <- sample
    (_, x) <- run t0 (unlines
      [ "first(&A) := A @ (1, 1)"
      , "function total(&A):"
      , "  (w, h) := table_size(A)"
      , "  total <- w + h + first(A)"
      , "x <- total(T)" ])
    x `shouldBe` 3 + 2 + 11

  it "say a parameter given a table must be `&`" $ do
    t0 <- sample
    let needs p = failsSaying ("`" ++ p ++ "` is given a table: write the parameter as `&" ++ p ++ "`.")
    run t0 "define put(A):\n  A @ (1, 1) <- 9\nrun put(T)" `shouldThrow` needs "A"
    run t0 "function f(A):\n  f <- A @ (1, 1)\nx <- f(T)" `shouldThrow` needs "A"
    run t0 "f(A) := A @ (1, 1)\nx <- f(T)" `shouldThrow` needs "A"

  it "have a size" $ do
    t0 <- sample
    (_, x) <- run t0 "(w, h) := table_size(T)\nx <- 10 w + h"
    x `shouldBe` 32

  it "can't be written out of range" $ do
    t0 <- sample
    run t0 "T @ (4, 1) <- 1" `shouldThrow` anyErrorCall

  it "can only be written by tools" $ do
    let src = unlines
          [ "@config \"P\"", "T : Table 2 of R", ""
          , "@viewer \"V\"", "T @ (1, 1) <- 1", "color <- red", ""
          , "@tool \"Fill\" for \"V\"", "on click:"
          , "  reset T to (viewer_width, viewer_height)"
          , "  T @ (1, 1) <- 2" ]
    builds src >>= (`shouldSatisfy` either ("Only a tool" `isInfixOf`) (const False))
    builds (unlines (filter (/= "T @ (1, 1) <- 1") (lines src))) `shouldReturn` Right ()

------------------------------------------------------------------------
-- Tables with more than two dimensions: the first two are in the plane

type LEnv = '[ '("T", 'TableT 3 'RealT), '("U", 'TableT 2 'RealT), '("x", 'RealT), '("xs", 'ListT 'RealT) ]

tableType3R :: TypeProxy ('TableT 3 'RealT)
tableType3R = TableType natSing RealType

-- | A 3 x 2 x 2 table whose cell (j, k, m) holds 100 m + 10 k + j, with
-- cell (j, k) centered on (j - 1) - (k - 1) i.
layered :: IO Table
layered = do
  Just t <- newTable RealType [3, 2, 2] (0, 0) (1, 1)
  forM_ [1 .. 3] $ \j -> forM_ [1 .. 2] $ \k -> forM_ [1 .. 2] $ \m ->
    writeCell RealType t [j, k, m] (fromIntegral (100 * m + 10 * k + j))
  pure t

parseL :: forall t. TypeProxy t -> String -> Either String (Value '(LEnv, t))
parseL ty src = withEnvironment layerEnv $ withKnownType ty $
  first (`P.ppFullError` src) (P.parseValue src)

layerEnv :: EnvironmentProxy LEnv
layerEnv = declare @"T" tableType3R $ declare @"U" tableType2R $ declare @"x" RealType
         $ declare @"xs" (ListType RealType) endOfDecls

evalL :: Table -> TypeProxy t -> String -> IO (HaskellType t)
evalL t ty src = do
  u <- sample
  case parseL ty src of
    Left err -> fail err
    Right v -> E.evaluate (evaluate v (Bind (Proxy @"T") tableType3R t $ Bind (Proxy @"U") tableType2R u
                                       $ Bind (Proxy @"x") RealType 0 $ Bind (Proxy @"xs") (ListType RealType) [] EmptyContext))

-- | Run some code with `T` (the given table), `U` (the 2-dimensional
-- sample), a real `x`, and a list of reals `xs`, giving back `T`, `x`,
-- and `xs`.
runL :: Table -> String -> IO (Table, Double, [Double])
runL t src = do
  u <- sample
  tRef <- newIORef t
  uRef <- newIORef u
  xRef <- newIORef 0
  xsRef <- newIORef []
  let refs = Bind (Proxy @"T") tableType3R tRef $ Bind (Proxy @"U") tableType2R uRef
           $ Bind (Proxy @"x") RealType xRef $ Bind (Proxy @"xs") (ListType RealType) xsRef EmptyContext
  code <- either (fail . (`ppFullError` src)) pure (parseCode (envProxy Proxy) noCommonDefs src)
  _ <- execStateT (interpretToIO (DrawHandler (const (pure ()))) code) refs
  (,,) <$> readIORef tRef <*> readIORef xRef <*> readIORef xsRef

layerSpec :: Spec
layerSpec = describe "tables with more than two dimensions" $ do

  it "look up a point in the first two dimensions, and indices in the rest" $ do
    t <- layered
    evalL t RealType "T @ (point (1 - i), 2)" `shouldReturn` 222
    evalL t RealType "T @ (point (2 + 0i), 1)" `shouldReturn` 113
    evalL t RealType "T @ (point (9 + 0i), 1) else -1" `shouldReturn` (-1)
    evalL t RealType "T @ (point (1 - i), 2) else -1" `shouldReturn` 222
    evalL t RealType "T @ (point (1 - i), 3)" `shouldThrow` anyErrorCall

  it "have points, in their first two dimensions" $ do
    t <- layered
    evalL t BooleanType "(1 - i) in T" `shouldReturn` True
    evalL t BooleanType "(1 + i) in T" `shouldReturn` False
    evalL t (Pair2Type IntegerType IntegerType) "table_cell(T, 2 - i)" `shouldReturn` Pair2 3 (2)
    evalL t ComplexType "table_point(T, (3, 2))" `shouldReturn` (2 :+ (-1))

  it "read a slice with one `*` as a list" $ do
    t <- layered
    evalL t (ListType RealType) "T @ (point (1 - i), *)" `shouldReturn` [122, 222]
    evalL t (ListType RealType) "T @ (*, 1, 2)" `shouldReturn` [211, 212, 213]
    evalL t (ListType RealType) "T @ (3, *, 1)" `shouldReturn` [113, 123]
    evalL t IntegerType "length(T @ (*, 2, 1))" `shouldReturn` 3
    evalL t (ListType RealType) "T @ (4, *, 1)" `shouldThrow` anyErrorCall

  it "need the right indices" $ do
    parseL RealType "T @ (point (1 - i))" `shouldSatisfy` isLeft
    parseL RealType "T @ (1, point (1 - i))" `shouldSatisfy` isLeft
    parseL RealType "T @ (1, 2)" `shouldSatisfy` isLeft
    parseL RealType "T @ point (1 - i)" `shouldSatisfy` isLeft
    parseL (ListType RealType) "T @ (*, *, 1)" `shouldSatisfy` isLeft
    parseL RealType "xs @ *" `shouldSatisfy` isLeft
    parseL RealType "point 1" `shouldSatisfy` isLeft

  it "are written at a point and indices" $ do
    t0 <- layered
    (t, x, _) <- runL t0 "T @ (point (1 - i), 2) <- 7\nx <- T @ (2, 2, 2)"
    x `shouldBe` 7
    readCell RealType t [2, 2, 1] `shouldBe` Just 122

  it "write a slice from a list as long as it" $ do
    t0 <- layered
    (t, _, xs) <- runL t0 "T @ (point (1 - i), *) <- [1, 2]\nxs <- T @ (2, 2, *)"
    xs `shouldBe` [1, 2]
    readSlice RealType t [Every, Fixed 1, Fixed 2] `shouldBe` Just [211, 212, 213]
    runL t0 "T @ (point (1 - i), *) <- [1, 2, 3]" `shouldThrow` anyErrorCall
    runL t0 "T @ (*, 1, 1) <- [1, 2]" `shouldThrow` anyErrorCall

  it "copy one slice onto another" $ do
    t0 <- layered
    (t, _, _) <- runL t0 "T @ (*, *, 1) <- T @ (*, *, 2)"
    readSlice RealType t [Every, Every, Fixed 1] `shouldBe` Just [211, 212, 213, 221, 222, 223]
    -- (from another table, and between slices of other dimensions)
    t1 <- layered
    (t', _, _) <- runL t1 "T @ (*, *, 2) <- U @ (*, *)\nT @ (1, *, *) <- T @ (3, *, *)"
    readSlice RealType t' [Every, Every, Fixed 2] `shouldBe` Just [13, 12, 13, 23, 22, 23]
    readSlice RealType t' [Fixed 1, Every, Fixed 1] `shouldBe` Just [113, 123]

  it "copy slices only of the same shape" $ do
    t0 <- layered
    runL t0 "T @ (*, *, 1) <- T @ (1, *, *)" `shouldThrow` anyErrorCall
    first (const ()) (parseCode layerEnv noCommonDefs "T @ (*, *, 1) <- T @ (*, 1, 1)") `shouldSatisfy` isLeft
    first (const ()) (parseCode layerEnv noCommonDefs "T @ (*, *, 1) <- xs") `shouldSatisfy` isLeft

  it "copy a table a viewer may be reading before writing a slice of it" $ do
    t0 <- layered
    freezeTable t0
    (t, _, _) <- runL t0 "T @ (*, *, 1) <- T @ (*, *, 2)\nT @ (1, 1, *) <- [0, 0]"
    readCell RealType t0 [1, 1, 1] `shouldBe` Just 111
    readCell RealType t [2, 1, 1] `shouldBe` Just 212
    readCell RealType t [1, 1, 2] `shouldBe` Just 0

  it "are resized in place, keeping their cells" $ do
    t0 <- layered
    freezeTable t0
    (t, _, _) <- runL t0 "resize T to (3, 2, 3) filled with -1"
    tableDims t `shouldBe` [3, 2, 3]
    tableOrigin t `shouldBe` tableOrigin t0
    tableStep t `shouldBe` tableStep t0
    readSlice RealType t [Fixed 2, Fixed 2, Every] `shouldBe` Just [122, 222, -1]
    tableDims t0 `shouldBe` [3, 2, 2]
    -- (growing and shrinking in the plane, at the right and the bottom)
    (t', _, _) <- runL t0 "resize T to (4, 1, 2)"
    readSlice RealType t' [Every, Fixed 1, Fixed 2] `shouldBe` Just [211, 212, 213, 0]
    -- (a new size needs one integer per dimension, and none negative)
    runL t0 "resize T to (3, 2, -1)" `shouldThrow` anyErrorCall
    first (const ()) (parseCode layerEnv noCommonDefs "resize T to (3, 2)") `shouldSatisfy` isLeft

  it "drop a layer by copying the later ones down and shrinking" $ do
    Just t0 <- newTable RealType [1, 1, 4] (0, 0) (1, 1)
    forM_ [1 .. 4] $ \m -> writeCell RealType t0 [1, 1, m] (fromIntegral m)
    (t, _, _) <- runL t0 (unlines
      [ "(w, h, n) := table_size(T)"
      , "for each m in range(2, n - 1):"
      , "  T @ (*, *, m) <- T @ (*, *, m + 1)"
      , "resize T to (w, h, n - 1)" ])
    readSlice RealType t [Fixed 1, Fixed 1, Every] `shouldBe` Just [1, 3, 4]

------------------------------------------------------------------------
-- Tables of tuples

type PEnv = '[ '("T", 'TableT 2 ('TupleT '[ 'ComplexT, 'IntegerT ])), '("x", 'ComplexT), '("n", 'IntegerT)
             , '("xs", 'ListT ('TupleT '[ 'ComplexT, 'IntegerT ])) ]

pairType :: TypeProxy ('TupleT '[ 'ComplexT, 'IntegerT ])
pairType = Pair2Type ComplexType IntegerType

tableTypeP :: TypeProxy ('TableT 2 ('TupleT '[ 'ComplexT, 'IntegerT ]))
tableTypeP = TableType natSing pairType

pairEnv :: EnvironmentProxy PEnv
pairEnv = declare @"T" tableTypeP $ declare @"x" ComplexType $ declare @"n" IntegerType
        $ declare @"xs" (ListType pairType) endOfDecls

-- | Run some code with a table of pairs `T`, a complex `x`, an integer
-- `n` and a list of pairs `xs`, giving back their final values.
runP :: Table -> String -> IO (Table, Complex Double, Int64, [HTuple '[ 'ComplexT, 'IntegerT ]])
runP t src = do
  tRef <- newIORef t
  xRef <- newIORef 0
  nRef <- newIORef 0
  xsRef <- newIORef []
  let refs = Bind (Proxy @"T") tableTypeP tRef $ Bind (Proxy @"x") ComplexType xRef
           $ Bind (Proxy @"n") IntegerType nRef $ Bind (Proxy @"xs") (ListType pairType) xsRef EmptyContext
  code <- either (fail . (`ppFullError` src)) pure (parseCode pairEnv noCommonDefs src)
  _ <- execStateT (interpretToIO (DrawHandler (const (pure ()))) code) refs
  (,,,) <$> readIORef tRef <*> readIORef xRef <*> readIORef nRef <*> readIORef xsRef

tupleSpec :: Spec
tupleSpec = describe "tables of tuples" $ do

  it "lay tuples out as lists do, each in a slot of a multiple of 8 bytes" $ do
    elementSize pairType `shouldBe` Just 24
    elementSize (Pair2Type BooleanType BooleanType) `shouldBe` Just 16
    elementSize (Pair2Type IntegerType (Pair2Type ComplexType IntegerType)) `shouldBe` Just 32
    elementSize (Pair2Type ColorType RealType) `shouldBe` Just 16

  it "are written and read a whole tuple at a time" $ do
    Just t0 <- newTable pairType [0, 0] (0, 0) (1, 1)
    (t, x, n, _) <- runP t0 (unlines
      [ "reset T to (3, 2) from 0 to 3 - 2i filled with (0, -1)"
      , "T @ (2, 1) <- (1 + 2i, 7)"
      , "(z, k) := T @ (2, 1)"
      , "(z2, m) := T @ (3, 2)"
      , "x <- z"
      , "n <- k + 10 m" ])
    x `shouldBe` (1 :+ 2)
    n `shouldBe` (7 - 10)
    readCell pairType t [1, 2] `shouldBe` Just (Pair2 0 (-1))

  it "keep the parts of neighboring tuples apart" $ do
    Just t <- newTable (Pair2Type BooleanType (Pair2Type ColorType IntegerType)) [4] (0, 0) (1, 1)
    forM_ [1 .. 4] $ \j -> writeCell (Pair2Type BooleanType (Pair2Type ColorType IntegerType)) t [j]
                                      (Pair2 (odd j) (Pair2 (rgbToColor (fromIntegral j, 2, 3)) (fromIntegral (100 * j))))
    map (fmap (\(Pair2 b (Pair2 _ k)) -> (b, k)) . readCell (Pair2Type BooleanType (Pair2Type ColorType IntegerType)) t . pure) [1 .. 4]
      `shouldBe` [Just (True, 100), Just (False, 200), Just (True, 300), Just (False, 400)]

  it "are read at a point, and in slices, as lists of tuples" $ do
    Just t0 <- newTable pairType [0, 0] (0, 0) (1, 1)
    (_, x, _, xs) <- runP t0 (unlines
      [ "reset T to (2, 2) from 0 to 2 - 2i"
      , "T @ (1, 2) <- (i, 1)"
      , "T @ (2, 2) <- (2i, 2)"
      , "(z, k) := T @ point (1.5 - 1.5i) else (0, 0)"
      , "x <- z"
      , "xs <- T @ (*, 2)" ])
    x `shouldBe` (0 :+ 2)
    xs `shouldBe` [Pair2 (0 :+ 1) 1, Pair2 (0 :+ 2) 2]

  it "fit a fallback or another branch to their tuples" $ do
    Just t0 <- newTable pairType [0, 0] (0, 0) (1, 1)
    (_, x, n, _) <- runP t0 (unlines
      [ "reset T to (2, 2) from 0 to 2 - 2i filled with (i, 3)"
      , "(z, k) := T @ point (9 + 0i) else (0, 4)"
      , "(w, m) := if k = 4 then (0, 1) else T @ (1, 1)"
      , "x <- z + w"
      , "n <- 10 k + m" ])
    x `shouldBe` 0
    n `shouldBe` 41

  it "are written from lists of tuples, copied, and resized" $ do
    Just t0 <- newTable pairType [0, 0] (0, 0) (1, 1)
    (t, _, _, _) <- runP t0 (unlines
      [ "reset T to (2, 2) from 0 to 2 - 2i"
      , "T @ (*, 1) <- [(1, 1), (2, 2)]"
      , "T @ (*, 2) <- T @ (*, 1)"
      , "resize T to (3, 2) filled with (9, 9)" ])
    readSlice pairType t [Every, Fixed 2] `shouldBe` Just [Pair2 1 1, Pair2 2 2, Pair2 9 9]

  it "need whole tuples written to them" $ do
    let bad src = first (const ()) (parseCode pairEnv noCommonDefs src) `shouldSatisfy` isLeft
    bad "T @ (1, 1) <- 1"
    bad "T @ (1, 1) <- (1, 2, 3)"
    bad "reset T to (2, 2) from 0 to 1 filled with 0"

packSpec :: Spec
packSpec = describe "packing tables, for saving" $ do

  it "packs each element's parts with no padding, little-endian" $ do
    Just t <- newTable pairType [2, 1] (0, 0) (1, 1)
    _ <- writeCell pairType t [1, 1] (Pair2 (1.5 :+ (-2)) 7)
    _ <- writeCell pairType t [2, 1] (Pair2 (0 :+ 0) (-1))
    packedElementSize pairType `shouldBe` Just 20
    Just bytes <- pure (packTable pairType t)
    BS.length bytes `shouldBe` 40
    -- (1.5 is 0x3FF8000000000000; -2 is 0xC000000000000000)
    BS.unpack (BS.take 20 bytes) `shouldBe`
      [0, 0, 0, 0, 0, 0, 0xF8, 0x3F, 0, 0, 0, 0, 0, 0, 0, 0xC0, 7, 0, 0, 0]
    BS.unpack (BS.drop 36 bytes) `shouldBe` [0xFF, 0xFF, 0xFF, 0xFF]

  it "unpacks what it packed, for any element type" $ do
    let nested = Pair2Type BooleanType (Pair2Type ColorType IntegerType)
    packedElementSize nested `shouldBe` Just 8
    Just t <- newTable nested [3, 2, 2] (-1, 2) (0.5, 0.25)
    forM_ [ [j, k, l] | j <- [1 .. 3], k <- [1, 2], l <- [1, 2] ] $ \ixs -> let (j, k, l) = (ixs !! 0, ixs !! 1, ixs !! 2) in
      writeCell nested t ixs (Pair2 (odd (j + k + l)) (Pair2 (rgbToColor (fromIntegral j, fromIntegral (10 * k), 200)) (fromIntegral (j - 5 * l))))
    Just bytes <- pure (packTable nested t)
    Right t' <- unpackTable nested [3, 2, 2] (-1, 2) (0.5, 0.25) bytes
    tableDims t' `shouldBe` [3, 2, 2]
    tableOrigin t' `shouldBe` (-1, 2)
    tableStep t' `shouldBe` (0.5, 0.25)
    forM_ [ [j, k, l] | j <- [1 .. 3], k <- [1, 2], l <- [1, 2] ] $ \ixs ->
      readCell nested t' ixs `shouldBe` readCell nested t ixs

  it "refuses data of the wrong length" $ do
    r <- unpackTable RealType [2, 2] (0, 0) (1, 1) (BS.replicate 31 0)
    either id (const "") r `shouldSatisfy` ("expected 32 bytes" `isInfixOf`)
