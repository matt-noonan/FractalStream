module Backend.LLVMSpec (spec) where

import Test.Hspec

import Language.Value
import Language.Draw
import Language.Code.Parser (parseCode, parseParsedCode, noCommonDefs)
import Language.Value.Parser (parseParsedValue)
import Actor.Event (EventArgument_, mutableVar, interpretedToolExec, ToolExec, Coordinate(..), runHandlerNow,
                    HandlerRun(..), HandlerCancelled(..), newCancelFlag, cancelRun)
import Data.DynamicValue
import Data.Color
import Language.Table (newTable, writeCell, freezeTable)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, intercalate)
import Control.Exception (IOException, ErrorCall(..), SomeException, try, throwIO)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, forever, replicateM, replicateM_, void, (>=>))
import System.Timeout (timeout)
import Actor.Viewer (ViewerFunction(..), runViewerFunction, ViewerArgs(..), ViewerIssues(..),
                     buildViewerContext, parseViewerScript)
import Actor.Viewer.Types (ViewerEnv)
import Foreign (allocaBytes, peekArray, Word8)
import Backend.LLVM
import Backend.LLVM.Code (compile)
import Language.Value.Arithmetic (euclidDiv, euclidMod, euclidModReal, roundHalfAway)
import Data.Int (Int32)
import Actor.Autocolor (AutocolorLookup, autocolorLookupFromFunction)
import System.IO.Unsafe (unsafePerformIO)

-- Deliberately plain string literals here, not a 'Text.RawString.QQ'
-- quasiquote: quasiquotes require Template Haskell, which forces GHC to
-- load this module's own transitive dependencies -- including
-- fractalstream-backend-llvm itself, and so llvm-hs's statically-linked,
-- every-target LLVM archive -- through its runtime (bytecode) linker at
-- compile time. That linker doesn't fold the duplicate weak symbols
-- LLVM's per-target code generators share, so it fails outright; a
-- normal compiled test executable never hits this since it links via
-- the system linker instead. See CLAUDE_NOTES.md.

spec :: Spec
spec = do

  describe "when compiling programs to LLVM" $ do

    it "generates the expected code for simple programs" $ do
      let env = declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
      let prog1 = "\nwhile x < y up to 1000 times:\n  x <- x + 1\ncolor <- rgb(y / x, 0, 0)\n"
      withCompiledCode (Proxy @"color") ColorType env prog1 $ \f -> do
        f1 <- invoke' env ColorType f 1.5 5 black 0 0 False 0 0
        f2 <- invoke' env ColorType f 1.5 2 black 0 0 False 0 0
        f1 `shouldBe` (rgbToColor (round (255 * 5 / 5.5 :: Double), 0, 0))
        f2 `shouldBe` (rgbToColor (round (255 * 2 / 2.5 :: Double), 0, 0))

    it "gives back a for-each body's stack space after each pass" $ do
      -- A declaration in a loop body is an `alloca` there, which -O2
      -- doesn't always remove: unless each pass gives its stack space
      -- back (as `while` loops do), a long `for each` overflows the stack.
      let env = declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"color" ColorType
              $ endOfDecls
          restores src = case parseCode env noCommonDefs src of
            Left _ -> error ("doesn't compile: " ++ src)
            Right code -> case compile (Proxy @"color") ColorType code of
              Left err -> error err
              Right m -> countOccurrences "llvm.stackrestore" (show m)
          straight = "\nt := x + 1\ny <- t\ncolor <- rgb(y, 0, 0)\n"
          looped = "\nfor each k in [1, 2, 3]:\n  t := x + k\n  y <- t\ncolor <- rgb(y, 0, 0)\n"
      restores looped `shouldSatisfy` (> restores straight)

    it "clamps rgb's components to [0, 1]" $ do
      let env = declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
      withCompiledCode (Proxy @"color") ColorType env "color <- rgb(x, y, x / y)\n" $ \f -> do
        invoke' env ColorType f 1.2 (-0.5) black 0 0 False 0 0 `shouldReturn` rgbToColor (255, 0, 0)
        invoke' env ColorType f (300 / 255) 0.5 black 0 0 False 0 0 `shouldReturn` rgbToColor (255, 128, 255)
        -- (0 / 0 is NaN, which counts as 0)
        invoke' env ColorType f 0 0 black 0 0 False 0 0 `shouldReturn` rgbToColor (0, 0, 0)

    it "computes // and mod as Euclidean division, as the interpreter" $ do
      let env = declare @"a" IntegerType
              $ declare @"b" IntegerType
              $ declare @"q" IntegerType
              $ declare @"r" IntegerType
              $ declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"m" RealType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
          lo = fromIntegral (minBound :: Int32)
          hi = fromIntegral (maxBound :: Int32)
          ints = [-7, -6, -3, -1, 0, 1, 3, 6, 7, lo, lo + 1, hi]
          -- (the expected answers at 32 bits, as the compiled code computes)
          at32 f a b = fromIntegral (f (fromIntegral a :: Int32) (fromIntegral b))
          reals = [-7.5, -3, -1, -1e-20, 0, 1e-20, 1, 2.5, 3, 7.5]
      withCompiledCode (Proxy @"color") ColorType env
          "color <- if a // b = q and mod(a, b) = r then white else black" $ \f ->
        forM_ ints $ \a -> forM_ ints $ \b -> do
          let q = at32 euclidDiv a b; r = at32 euclidMod a b
          c <- invoke' env ColorType f a b q r 0 0 0 black 0 0 False 0 0
          (a, b, c) `shouldBe` (a, b, white)
      -- (reals are equal within the vanishing radius, the last argument)
      withCompiledCode (Proxy @"color") ColorType env
          "color <- if mod(x, y) = m then white else black" $ \f ->
        do bad <- fmap (concat . concat) $ forM reals $ \x -> forM reals $ \y -> do
             c <- invoke' env ColorType f 0 0 0 0 x y (euclidModReal x y) black 0 0 False 0 1e-100
             pure [ (x, y, euclidModReal x y) | c /= white ]
           bad `shouldBe` []

    it "rounds a half away from zero, as the interpreter" $ do
      let env = declare @"x" RealType
              $ declare @"n" IntegerType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
          xs = [ -3.5, -2.5, -2.4999, -1.5, -0.5, -0.49999999999999994, 0, 0.49999999999999994
               , 0.5, 1.5, 2.4999, 2.5, 2.9999999, 3.5, 1000000.5, -1000000.5 ]
      withCompiledCode (Proxy @"color") ColorType env "color <- if round(x) = n then white else black" $ \f ->
        forM_ xs $ \x -> do
          c <- invoke' env ColorType f x (truncate (roundHalfAway x)) black 0 0 False 0 0
          (x, c) `shouldBe` (x, white)

    it "takes a list (or a table) from either branch of an if/then/else" $ do
      let env = declare @"x" RealType
              $ declare @"n" IntegerType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
      withCompiledCode (Proxy @"color") ColorType env
          "xs := if x > 0 then [1.0, 2.0] else [3.0, 4.0, 5.0]\ncolor <- if length(xs) = n then white else black" $ \f -> do
        invoke' env ColorType f 1 2 black 0 0 False 0 0 `shouldReturn` white
        invoke' env ColorType f (-1) 3 black 0 0 False 0 0 `shouldReturn` white

    it "saturates a real made an integer, as the wasm and GPU backends" $ do
      let env = declare @"x" RealType
              $ declare @"n" IntegerType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
          hi = fromIntegral (maxBound :: Int32)
          lo = fromIntegral (minBound :: Int32)
          cases = [ (0 / 0, 0), (1 / 0, hi), (-1 / 0, lo), (1e12, hi), (-1e12, lo)
                  , (2147483647.4, hi), (-2147483648.4, lo) ]
      forM_ ["round", "floor", "ceiling"] $ \fn ->
        withCompiledCode (Proxy @"color") ColorType env
            ("color <- if " ++ fn ++ "(x) = n then white else black") $ \f ->
          forM_ cases $ \(x, n) -> do
            c <- invoke' env ColorType f x n black 0 0 False 0 0
            -- (x shown: NaN isn't equal to itself)
            (fn, show x, c) `shouldBe` (fn, show x, white)

    it "computes hsv and hsl colors as Data.Color does" $ do
      let env = declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
          -- (rounding to a byte may go the other way: compiled code rounds
          -- halves up, the interpreter to even)
          within1 c1 c2 =
            let (r1, g1, b1) = colorToRGB c1
                (r2, g2, b2) = colorToRGB c2
                d a b = abs (fromIntegral a - fromIntegral b :: Int)
            in maximum [d r1 r2, d g1 g2, d b1 b2] <= 1
          points = [ (h, a) | h <- [-0.3, 0, 0.1, 0.45, 0.7, 1.2], a <- [-1, 0, 0.3, 0.8, 1, 2] ]
      withCompiledCode (Proxy @"color") ColorType env "color <- hsv(x, y, 0.8)" $ \f ->
        forM_ points $ \(h, a) -> do
          c <- invoke' env ColorType f h a black 0 0 False 0 0
          c `shouldSatisfy` within1 (hsvToColor (h, max 0 (min 1 a), 0.8))
      withCompiledCode (Proxy @"color") ColorType env "color <- hsl(x, 0.7, y)" $ \f ->
        forM_ points $ \(h, a) -> do
          c <- invoke' env ColorType f h a black 0 0 False 0 0
          c `shouldSatisfy` within1 (hslToColor (h, 0.7, a))

    it "can compile a basic Mandelbrot set program" $ do
      let env = declare @"x" RealType
              $ declare @"y" RealType
              $ declare @"maxRadius" RealType
              $ declare @"maxIter" IntegerType
              $ declare @"color" ColorType
              $ declare @"[internal] iteration count" IntegerType
              $ declare @"[internal] iteration limit" IntegerType
              $ declare @"[internal] stuck" BooleanType
              $ declare @"[internal] escape radius" RealType
              $ declare @"[internal] vanishing radius" RealType
              $ endOfDecls
      let mandel = "\nC : C := x + i y\nz : C := 0\nk : Z := 0\n\
                   \while |z|^2 < maxRadius^2 and k < maxIter up to 1000 times:\n\
                   \  z <- z^2 + C\n\
                   \  k <- k + 1\n\
                   \if k = maxIter:\n\
                   \  color <- blue\n\
                   \else:\n\
                   \  color <- red"

      withCompiledCode (Proxy @"color") ColorType env mandel $ \f -> do
        v1 <- invoke' env ColorType f 1 1 10 100 black 0 0 False 0 0
        v1 `shouldBe` red
        v2 <- invoke' env ColorType f (-1) 0.1 10 100 black 0 0 False 0 0
        v2 `shouldBe` blue
        v3 <- invoke' env ColorType f (-0.123) 0.745 10 100 black 0 0 False 0 0
        v3 `shouldBe` blue

  describe "when compiling tool handlers that use text" $ do

    let scripts =
          [ ("a literal", "write \"hello\" at 1 + 2i")
          , ("numbers of each type",
             "write n at 0\nwrite x at 0\nwrite z at 0\nwrite 0.1 + x at 0")
          , ("concatenation", "write text(\"z = \", z, \", n = \", n) at 0.5")
          , ("non-ASCII text, set back on the host", "msg <- text(msg, \"★₁\", \"γ\")")
          , ("text built up in a loop",
             "repeat up to 3 times:\n  msg <- text(msg, \" A\")\n  n <- n + 1\nwhile true\nwrite msg at 0")
          , ("if/then/else", "write (if n > 2 then \"big\" else \"small\") at 0")
          , ("the empty string", "msg <- \"\"\nwrite text(msg, msg) at 0")
          , ("a local text variable", "t := text(\"k=\", n)\nwrite t at 0\nmsg <- t")
          , ("shapes, markers and lines",
             "draw line from 0 to z\ndraw line from 0.1 to z\ndraw circle at z with radius 0.5\n\
             \draw filled circle at z with radius 6 pixels\ndraw circle at 0 with radius x pixels\n\
             \draw filled rectangle from 0 to 1 + i")
          ]

    mapM_ (\(name, src) ->
            it ("matches the interpreter: " ++ name) $ withJIT $ \jit -> do
              compiled    <- runTool (compiledToolExec jit noAutocolor) src
              interpreted <- runTool interpretedToolExec src
              compiled `shouldBe` interpreted)
          scripts

  describe "when compiling complex square roots and powers" $ do

    -- (`z - z` rather than a literal 0, so nothing is folded away)
    let scripts =
          [ ("sqrt at 0", "x <- |sqrt(z - z)|\nwrite sqrt(z - z) at 0")
          , ("sqrt on each side of the branch cut",
             "write sqrt(-4 + 0 (z - z)) at 0\nwrite sqrt(-4 - 0.000001 i) at 0\n\
             \write sqrt(-4 + 0.000001 i) at 0\nwrite sqrt(3 - 4i) at 0\nwrite sqrt(z) at 0")
          , ("powers at 0", "write (z - z)^(1/2) at 0\nwrite (z - z)^(1/3 + i) at 0\n\
             \write (z - z)^(-1/2) at 0\nwrite (z - z)^(z - z) at 0")
          , ("z^0", "write z^(z - z) at 0")
          ]

    mapM_ (\(name, src) ->
            it ("matches the interpreter: " ++ name) $ withJIT $ \jit -> do
              compiled    <- runTool (compiledToolExec jit noAutocolor) src
              interpreted <- runTool interpretedToolExec src
              compiled `shouldBe` interpreted)
          scripts

    it "takes sqrt(0) to 0" $ withJIT $ \jit -> do
      (drawn, (_, _, x), _) <- runTool (compiledToolExec jit noAutocolor)
                                       "x <- |sqrt(z - z)| + |(z - z)^(1/2)|\nwrite sqrt(z - z) at 0"
      x `shouldBe` 0
      drawn `shouldSatisfy` all (not . ("NaN" `isInfixOf`))

    it "takes square roots of very large and very small numbers" $ withJIT $ \jit -> do
      -- 2^(1/4) e^(i pi/8), scaled; |...| here only sees numbers near 1
      let src = "x <- |sqrt((1 + i) * 10^200) / 10^100 - 2^(1/4) * exp(i pi / 8)|\n\
                \x <- x + |10^100 * sqrt((1 - i) * 10^(-200)) - 2^(1/4) * exp(-i pi / 8)|"
      (_, (_, _, compiled), _)    <- runTool (compiledToolExec jit noAutocolor) src
      (_, (_, _, interpreted), _) <- runTool interpretedToolExec src
      compiled `shouldSatisfy` (< 1.0e-12)
      interpreted `shouldSatisfy` (< 1.0e-12)

    it "takes absolute values of very large and very small numbers" $ withJIT $ \jit -> do
      let src = "x <- |(3 + 4i) * 10^300| / 10^300 - 5\n\
                \x <- |x| + |(3 - 4i) * 10^(-300)| * 10^300 - 5"
      (_, (_, _, compiled), _)    <- runTool (compiledToolExec jit noAutocolor) src
      (_, (_, _, interpreted), _) <- runTool interpretedToolExec src
      abs compiled `shouldSatisfy` (< 1.0e-12)
      abs interpreted `shouldSatisfy` (< 1.0e-12)

    it "rounds a negative power of an integer toward zero, as the interpreter does" $ withJIT $ \jit -> do
      -- (k is a variable, so these powers are integers: 2^k is 1/8, so 0;
      -- 1^k is 1; (-1)^k is -1, and (-1)^(k - 1) is 1; 0^k is 0)
      let src = "k := 0 - 3\n\
                \n <- 10000 * (2^k) + 1000 * (1^k) + 100 * ((-1)^k) + 10 * ((-1)^(k - 1)) + (0^k)\n\
                \x <- 2^k"
      (_, (_, compiledN, compiledX), _)       <- runTool (compiledToolExec jit noAutocolor) src
      (_, (_, interpretedN, interpretedX), _) <- runTool interpretedToolExec src
      compiledN `shouldBe` 910
      interpretedN `shouldBe` 910
      -- (and used as a real, it's the fraction)
      compiledX `shouldBe` 0.125
      interpretedX `shouldBe` 0.125

  describe "when compiling tool handlers that use lists" $ do

    let scripts =
          [ ("appending to a list", "pts <- append(pts, z)")
          , ("transforming a list", "pts <- transform(pts, p ⟼ p^2 + z)")
          , ("removing everything", "pts <- remove(pts, p ⟼ true)")
          , ("a list of lists, like spider's legs",
             "legs <- append(legs, [z, 2z])\nlegs <- prepend(legs, pts)\n"
             ++ "legs <- transform(legs, leg ⟼ append(leg, 0))")
          , ("drawing from a list of lists",
             "for each leg in legs:\n  for each p in leg:\n    draw point at p")
          , ("a list of text", "words <- append(words, text(\"n=\", n))\n"
             ++ "for each w in words:\n  write w at 0")
          , ("leaving lists alone", "write length(legs) at 0")
            -- 600 appends copy ~4 MB of list nodes, overflowing the first
            -- arenas; draw commands must still happen exactly once
            -- (pts has 2 elements: `pts @ 6` would be out of range)
          , ("`and` and `or` skipping their right side",
             "if length(pts) > 5 and re(pts @ 6) > 0:\n  n <- 7\n"
             ++ "x <- if length(pts) < 5 or re(pts @ 6) > 0 then 1 else 2")
          , ("outgrowing the first arenas",
             "draw point at z\nks := range(1, 600)\nfor each k in ks:\n  pts <- append(pts, z)\n"
             ++ "write length(pts) at 0")
          ]

    mapM_ (\(name, src) ->
            it ("matches the interpreter: " ++ name) $ withJIT $ \jit -> do
              compiled    <- runTool (compiledToolExec jit noAutocolor) src
              interpreted <- runTool interpretedToolExec src
              compiled `shouldBe` interpreted)
          scripts

  describe "when a tool handler runs in two steps" $ do
    -- (a tool with one variable, n = 2; it doesn't draw)
    let oneVar :: (DrawSink -> ToolExec) -> String -> IO (Variable Int64, HandlerRun)
        oneVar exec src = do
          vN <- newVariable (2 :: Int64)
          let ctx = Bind (Proxy @"n") IntegerType (mutableVar vN) EmptyContext
          code <- either (fail . show) pure (parseCode (contextToEnv ctx) noCommonDefs src)
          invoker <- exec noDrawing (contextToEnv ctx) code
          pure (vN, invoker ctx)
        changesOnlyWhenApplied :: (DrawSink -> ToolExec) -> IO ()
        changesOnlyWhenApplied exec = do
          (vN, r) <- oneVar exec "n <- 7"
          apply <- startHandlerRun r =<< newCancelFlag
          getDynamic vN `shouldReturn` 2
          apply
          getDynamic vN `shouldReturn` 7

    it "changes nothing until its effects are applied (compiled)" $ withJIT $ \jit ->
      changesOnlyWhenApplied (compiledToolExec jit noAutocolor)

    it "changes nothing until its effects are applied (interpreted)" $
      changesOnlyWhenApplied interpretedToolExec

    it "stops a compiled handler's loop when asked to, changing nothing" $ withJIT $ \jit -> do
      -- (a loop that would run for a long time: the iteration limit is
      -- huge, for integers in compiled code, which have 32 bits)
      vN <- newVariable (2 :: Int64)
      vI <- newVariable (0 :: Int64)
      vL <- newVariable (2 ^ (30 :: Int) :: Int64)
      vS <- newVariable False
      let ctx = Bind (Proxy @"n") IntegerType (mutableVar vN)
              $ Bind (Proxy @"[internal] iteration count") IntegerType (mutableVar vI)
              $ Bind (Proxy @"[internal] iteration limit") IntegerType (mutableVar vL)
              $ Bind (Proxy @"[internal] stuck") BooleanType (mutableVar vS)
              $ EmptyContext
      code <- either (fail . show) pure
                (parseCode (contextToEnv ctx) noCommonDefs "while true:\n  n <- n + 1")
      invoker <- compiledToolExec jit noAutocolor noDrawing (contextToEnv ctx) code
      let r = invoker ctx
      flag <- newCancelFlag
      result <- newEmptyMVar
      _ <- forkIO (try @HandlerCancelled (startHandlerRun r flag) >>= putMVar result)
      threadDelay 100000
      cancelRun flag
      timeout 5000000 (takeMVar result) >>= \case
        Nothing -> expectationFailure "it didn't stop"
        Just (Left HandlerCancelled) -> pure ()
        Just (Right _) -> expectationFailure "it finished instead of stopping"
      getDynamic vN `shouldReturn` 2

  describe "when a compiled tool handler fails" $ do

    it "reports a bad list index as such, like the interpreter" $ withJIT $ \jit -> do
      let src = "draw point at z\nx <- re(pts @ 5)"
      runTool (compiledToolExec jit noAutocolor) src
        `shouldThrow` (\e -> "table index was out of range" `isInfixOf` show (e :: IOException))
      runTool interpretedToolExec src
        `shouldThrow` (\(ErrorCall msg) -> msg == "List index 5 is out of range")

    it "retries after an overflow, even if it also caused a bad index" $ withJIT $ \jit -> do
      -- the first arena overflows while building ks, leaving it (and so
      -- big) cut short, so `big @ 50000` is out of range in that run
      let src = "ks := range(1, 100000)\nbig := transform(ks, k ⟼ z)\nx <- re(big @ 50000)"
      compiled    <- runTool (compiledToolExec jit noAutocolor) src
      interpreted <- runTool interpretedToolExec src
      compiled `shouldBe` interpreted

  describe "list and text literals" $ do

    it "compiles a long list of text literals quickly, with the right texts" $ withJIT $ \jit -> do
      -- Literals once allocated each node, and each text, with its own
      -- overflow check, which LLVM's alias analysis took time superlinear
      -- in the literal's length to see through: 400 texts took ~9 s to
      -- compile, 800 far longer. Repeated texts (and an empty one) each
      -- get a constant of their own.
      let texts = [ "label " ++ show k | k <- [1 .. 800 :: Int] ] ++ ["★", "★", ""]
          src = unlines
            [ "words <- [" ++ intercalate ", " (map show texts) ++ "]"
            , "msg <- words @ 801"
            , "write words @ 800 at z"
            , "write words @ 803 at z"
            , "n <- length(words)" ]
      compiled <- timeout 20000000 (runTool (compiledToolExec jit noAutocolor) src)
      interpreted <- runTool interpretedToolExec src
      compiled `shouldBe` Just interpreted

    it "gives the interpreter's results for every list operation" $ withJIT $ \jit -> do
      let src = unlines
            [ "ks := range(3, 7)"
            , "ks <- join(ks, [], range(5, 4), [10])"
            , "n <- ks @ 1 + ks @ (-1) + 10 (ks @@ 0) + 100 (ks @@ 13) + 1000 (ks @@ (-2)) + length(range(5, 4))"
            , "evens := remove(ks, k ⟼ mod(k, 2) = 1)"
            , "none := remove(ks, k ⟼ true)"
            , "n <- n + 10000 length(evens) + 100000 length(none) + 1000000 (evens @ 2)"
            , "pts <- transform(pts, p ⟼ p + z)"
            , "pts <- append(pts, find(pts, p ⟼ re(p) > 1.5, 0))"
            , "pts <- prepend(pts, 7i)"
            , "legs <- append(prepend(legs, []), pts)"
            , "words <- join(words, [\"x\"], remove(words, w ⟼ true), [\"y\"])"
            , "for each l in legs:"
            , "  x <- x + length(l)"
            , "with first p matching im(p) < 0 in pts:"
            , "  z <- p"
            , "else:"
            , "  z <- 0"
            , "msg <- text(length(legs), \"/\", words @ (-1))" ]
      compiled    <- runTool (compiledToolExec jit noAutocolor) src
      interpreted <- runTool interpretedToolExec src
      compiled `shouldBe` interpreted

    it "reports cyclic indexing of the empty list as a bad index" $ withJIT $ \jit -> do
      let src = "ks := remove(range(1, 3), k ⟼ true)\nn <- ks @@ 1"
      runTool (compiledToolExec jit noAutocolor) src
        `shouldThrow` (\e -> "index was out of range" `isInfixOf` show (e :: IOException))

  describe "when rendering a viewer" $ do

    let -- Render a 4x4 block of a script that's fine for n = 0, indexes a
        -- list out of range for n = 1, and runs out of its 1 MB of
        -- scratch memory for n = 2 (a list of 200000 integers takes 1.6 MB).
        render :: LLVMJit -> Int64 -> IO (ViewerIssues, [Word8])
        render jit n = do
          let env = envProxy (Proxy @(ViewerEnv '[ '("n", 'IntegerT) ]))
              src = "color <- blue\nxs := [1, 2, 3]\n"
                 ++ "if n = 1:\n  k := xs @ 5\n  color <- if k > 0 then red else green\n"
                 ++ "if n = 2:\n  ks := range(1, 200000)\n"
                 ++ "  color <- if length(ks) > 0 then red else green"
          code <- either (fail . show) pure (parseCode env noCommonDefs src)
          withJittedViewer jit noAutocolor code $ \vf ->
            allocaBytes (3 * 4 * 4) $ \buf -> do
              issues <- runViewerFunction vf (Bind (Proxy @"n") IntegerType n EmptyContext) ViewerArgs
                { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
                , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
                , vaBuffer = buf }
              (issues,) <$> peekArray (3 * 4 * 4) buf
        allPixels (r, g, b) = concat (replicate 16 [r, g, b])

    it "reports no issues for a script without problems" $ withJIT $ \jit -> do
      (issues, pixels) <- render jit 0
      issues `shouldBe` mempty
      pixels `shouldBe` allPixels (colorToRGB blue)

    it "reports a list indexed out of range, drawn in magenta" $ withJIT $ \jit -> do
      (issues, pixels) <- render jit 1
      issues `shouldBe` ViewerIssues { viOutOfMemory = False, viBadIndex = True }
      pixels `shouldBe` allPixels (255, 0, 255)

    -- `and` and `or` only evaluate their right side when the left doesn't
    -- decide (xs has 3 elements, so `xs @ 5` is out of range).
    let shortCircuit :: LLVMJit -> String -> IO (ViewerIssues, [Word8])
        shortCircuit jit cond = do
          let env = envProxy (Proxy @(ViewerEnv '[]))
              src = "xs := [1, 2, 3]\ncolor <- if " ++ cond ++ " then green else red"
          code <- either (fail . show) pure (parseCode env noCommonDefs src)
          withJittedViewer jit noAutocolor code $ \vf ->
            allocaBytes (3 * 4 * 4) $ \buf -> do
              issues <- runViewerFunction vf EmptyContext ViewerArgs
                { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
                , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
                , vaBuffer = buf }
              (issues,) <$> peekArray (3 * 4 * 4) buf
        badIndex = ViewerIssues { viOutOfMemory = False, viBadIndex = True }

    it "skips the right side of `and` when the left is false" $ withJIT $ \jit -> do
      (issues, pixels) <- shortCircuit jit "not (length(xs) > 5 and re(xs @ 5) > 0)"
      issues `shouldBe` mempty
      pixels `shouldBe` allPixels (colorToRGB green)

    it "skips the right side of `or` when the left is true" $ withJIT $ \jit -> do
      (issues, pixels) <- shortCircuit jit "length(xs) < 5 or re(xs @ 5) > 0"
      issues `shouldBe` mempty
      pixels `shouldBe` allPixels (colorToRGB green)

    it "still evaluates the right side of `and` when the left is true" $ withJIT $ \jit -> do
      (issues, _) <- shortCircuit jit "length(xs) < 5 and re(xs @ 5) > 0"
      issues `shouldBe` badIndex

    it "still evaluates the right side of `or` when the left is false" $ withJIT $ \jit -> do
      (issues, _) <- shortCircuit jit "length(xs) > 5 or re(xs @ 5) > 0"
      issues `shouldBe` badIndex

    it "reports running out of scratch memory, drawn in magenta" $ withJIT $ \jit -> do
      (issues, pixels) <- render jit 2
      issues `shouldBe` ViewerIssues { viOutOfMemory = True, viBadIndex = False }
      pixels `shouldBe` allPixels (255, 0, 255)

    it "asks the host for autocolors" $ withJIT $ \jit -> do
      calls <- newIORef []
      let lookupAc adds n x y = do
            atomicModifyIORef' calls (\cs -> ((adds, n, x, y) : cs, ()))
            pure (rgbToColor (10, 20, 30))
          env = envProxy (Proxy @(ViewerEnv '[ '("n", 'IntegerT) ]))
          src = "c := nearest_autocolor(4, 1)\nd := get_autocolor(5, 1)\ncolor <- autocolor(3, 0.5 + 0.25 i)"
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      acLookup <- autocolorLookupFromFunction lookupAc
      pixels <- withJittedViewer jit acLookup code $ \vf ->
        allocaBytes (3 * 4 * 4) $ \buf -> do
          _ <- runViewerFunction vf (Bind (Proxy @"n") IntegerType 0 EmptyContext) ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
            , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
            , vaBuffer = buf }
          peekArray (3 * 4 * 4) buf
      pixels `shouldBe` concat (replicate 16 [10, 20, 30])
      made <- readIORef calls
      length made `shouldBe` 48
      filter (\(m, _, _, _) -> m == AddPoint) made `shouldSatisfy` all (== (AddPoint, 3, 0.5, 0.25))
      filter (\(m, _, _, _) -> m == NearestPoint) made `shouldSatisfy` all (== (NearestPoint, 4, 1, 0))
      filter (\(m, _, _, _) -> m == BlendPoints) made `shouldSatisfy` all (== (BlendPoints, 5, 1, 0))

    it "evaluates only the branch an if/then/else takes" $ withJIT $ \jit -> do
      calls <- newIORef []
      let lookupAc adds n x y = do
            atomicModifyIORef' calls (\cs -> ((adds, n, x, y) : cs, ()))
            pure (rgbToColor (10, 20, 30))
          env = envProxy (Proxy @(ViewerEnv '[ '("n", 'IntegerT) ]))
          src = "color <- if n = 1 then autocolor(3, 0) else nearest_autocolor(4, 0)"
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      acLookup <- autocolorLookupFromFunction lookupAc
      _ <- withJittedViewer jit acLookup code $ \vf ->
        allocaBytes (3 * 4 * 4) $ \buf -> runViewerFunction vf (Bind (Proxy @"n") IntegerType 0 EmptyContext) ViewerArgs
          { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
          , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
          , vaBuffer = buf }
      made <- readIORef calls
      length made `shouldBe` 16
      made `shouldSatisfy` all (\(m, _, _, _) -> m == NearestPoint)

    it "gets every arena back, however often renders are cancelled" $ do
      -- Renders on many threads, killed at random moments over and over (as
      -- a redraw cancels a tile's render). Closing the JIT session collects
      -- every arena back, so if a cancelled render lost one -- its release
      -- interrupted while waiting to return it -- this would never finish.
      let env = envProxy (Proxy @(ViewerEnv '[]))
      code <- either (fail . show) pure (parseCode env noCommonDefs "color <- blue")
      finished <- timeout 20000000 $ withJIT $ \jit ->
        withJittedViewer jit noAutocolor code $ \vf -> do
          let renderOnce = allocaBytes (3 * 8 * 8) $ \buf -> void $ runViewerFunction vf EmptyContext ViewerArgs
                { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
                , vaWidth = 8, vaHeight = 8, vaSubsamples = 1
                , vaBuffer = buf }
          replicateM_ 300 $ do
            threads <- replicateM 16 (forkIO (forever renderOnce))
            threadDelay 300
            mapM_ killThread threads
      finished `shouldBe` Just ()

    it "starts each pixel's color at grey" $ withJIT $ \jit -> do
      -- Only the first pixel sets the color, since n is changed afterwards
      -- (and stays changed for the rest of the block).
      let env = envProxy (Proxy @(ViewerEnv '[ '("n", 'IntegerT) ]))
          src = "if n = 0:\n  color <- red\nn <- 1"
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      pixels <- withJittedViewer jit noAutocolor code $ \vf ->
        allocaBytes (3 * 4 * 4) $ \buf -> do
          _ <- runViewerFunction vf (Bind (Proxy @"n") IntegerType 0 EmptyContext) ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
            , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
            , vaBuffer = buf }
          peekArray (3 * 4 * 4) buf
      let (r, g, b) = colorToRGB red
          (gr, gg, gb) = colorToRGB grey
      pixels `shouldBe` [r, g, b] ++ concat (replicate 15 [gr, gg, gb])

    it "renders a real viewer, with pixels that aren't square" $ withJIT $ \jit -> do
      -- Pixels 0.1 wide and 0.2 high, from (0, 0): the second row is at
      -- y = -0.2, and the second column at x = 0.1.
      let src = "color <- if pixel_height = 2 pixel_width and pixel_size = pixel_width "
             ++ "then (if y < -0.1 then (if x > 0.05 then red else green) else blue) else black"
      vc <- either fail pure (buildViewerContext EmptyEnvProxy EmptyContext (RealCoordinates "x" "y")
                                Nothing Nothing Nothing)
      parsed <- either (fail . show) pure (parseParsedCode noCommonDefs src)
      code <- either (fail . snd) pure (parseViewerScript False (Just "pixel_size") vc parsed)
      pixels <- withJittedViewer jit noAutocolor code $ \vf ->
        allocaBytes (3 * 2 * 2) $ \buf -> do
          _ <- runViewerFunction vf EmptyContext ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.2), vaPixel = (0.1, 0.2)
            , vaWidth = 2, vaHeight = 2, vaSubsamples = 1
            , vaBuffer = buf }
          peekArray (3 * 2 * 2) buf
      let rgb c = let (r, g, b) = colorToRGB c in [r, g, b]
      pixels `shouldBe` concatMap rgb [blue, blue, green, red]

    it "compiles tuple assignment, iteration, and norms" $ withJIT $ \jit -> do
      -- (0, 0) iterates to (1, 1), (2, 2), ... and escapes (length > 4)
      -- when x = 3; (0.1, 0) to (1.1, 1), ... when x = 3.1.
      let src = "x, y <- y, x\n"
             ++ "iterate (x, y) -> (x + 1, y + 1) until (x, y) escapes\n"
             ++ "color <- if (x, y) = (3, 3) then red else if (x, y) = (3, 3.1) then green else blue"
      four <- either (fail . show) pure (parseParsedValue "4")
      vc <- either fail pure (buildViewerContext EmptyEnvProxy EmptyContext (RealCoordinates "x" "y")
                                Nothing (Just four) Nothing)
      parsed <- either (fail . show) pure (parseParsedCode noCommonDefs src)
      code <- either (fail . snd) pure (parseViewerScript False Nothing vc parsed)
      pixels <- withJittedViewer jit noAutocolor code $ \vf ->
        allocaBytes (3 * 2) $ \buf -> do
          _ <- runViewerFunction vf EmptyContext ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
            , vaWidth = 2, vaHeight = 1, vaSubsamples = 1
            , vaBuffer = buf }
          peekArray (3 * 2) buf
      let rgb c = let (r, g, b) = colorToRGB c in [r, g, b]
      pixels `shouldBe` concatMap rgb [red, green]

    it "supports pairs, and lists of pairs" $ withJIT $ \jit -> do
      let env = envProxy (Proxy @(ViewerEnv '[]))
          src = unlines
            [ "p := (1.0, 2.0)"
            , "p <- (2.0, 3.0)"
            , "ps := [(1.0, 2.0), (3.0, 4.0)]"
            , "ps <- append(ps, p)"
            , "bs : List of (Boolean x C) := [(true, 1 + i)]"
            , "count := 0"
            , "for each q in ps:"
            , "  count <- count + 1"
            , "color <- if count = 3 and length(bs) = 1 then green else red" ]
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      pixels <- withJittedViewer jit noAutocolor code $ \vf ->
        allocaBytes (3 * 4 * 4) $ \buf -> do
          _ <- runViewerFunction vf EmptyContext ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
            , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
            , vaBuffer = buf }
          peekArray (3 * 4 * 4) buf
      pixels `shouldBe` allPixels (colorToRGB green)

    -- Compiling takes turns (see 'LLVMJit'), so viewers can be compiled
    -- on any thread.
    let -- (a 4x4 block of one of 48 different colors)
        colorBlock :: LLVMJit -> Int -> IO [Word8]
        colorBlock jit k = do
          let env = envProxy (Proxy @(ViewerEnv '[]))
              src = "color <- rgb(" ++ show k ++ " / 48, 1 - " ++ show k ++ " / 48, 0.5)"
          code <- either (fail . show) pure (parseCode env noCommonDefs src)
          vf <- jittedViewer jit noAutocolor code
          allocaBytes (3 * 4 * 4) $ \buf -> do
            _ <- runViewerFunction vf EmptyContext ViewerArgs
              { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
              , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
              , vaBuffer = buf }
            peekArray (3 * 4 * 4) buf

    it "compiles viewers on many threads at once" $ withJIT $ \jit -> do
      expected <- mapM (colorBlock jit) [0 .. 47]
      -- (8 threads, compiling 6 viewers each, all at once)
      dones <- forM [0 .. 7] $ \t -> do
        done <- newEmptyMVar
        _ <- forkIO $ (try @SomeException >=> putMVar done) $
               mapM (\j -> let k = 6 * t + j in (k,) <$> colorBlock jit k) [0 .. 5]
        pure done
      results <- concat <$> mapM (takeMVar >=> either throwIO pure) dones
      length results `shouldBe` 48
      forM_ results $ \(k, pixels) -> pixels `shouldBe` (expected !! k)

    it "lets go of the compile lock however a compile ends" $ withJIT $ \jit -> do
      -- (one that fails...)
      failed <- try @ErrorCall (withCompileLock jit (throwIO (ErrorCall "no") :: IO ()))
      failed `shouldBe` Left (ErrorCall "no")
      -- (...and one that's stopped)
      holding <- newEmptyMVar
      t <- forkIO (withCompileLock jit (putMVar holding () >> forever (threadDelay 100000)))
      takeMVar holding
      killThread t
      -- (so the next compile can go ahead)
      timeout 20000000 (colorBlock jit 7) >>= (`shouldSatisfy` (/= Nothing))

    it "renders many blocks at once from one binding of the values" $ withJIT $ \jit -> do
      -- A render binds the configuration's values once (marshalling them
      -- for compiled code), then renders its blocks with them on many
      -- threads at once: every block must see the same table, list and
      -- complex number.
      let env = envProxy (Proxy @(ViewerEnv SharedArgsEnv))
          src = "color <- if T @ (2, 3) > 22 and T @ (3, 2) < 1 and re(xs @ 2) > 4 and im(w) > 6 then green else red"
          greenPixels = concat (replicate 16 (let (r, g, b) = colorToRGB green in [r, g, b]))
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      t <- maybe (fail "couldn't make the table") pure =<< newTable RealType [4, 4] (0, 0) (1, 1)
      _ <- writeCell RealType t [2, 3] 23
      freezeTable t
      let args = Bind (Proxy @"T") typeProxy t
               $ Bind (Proxy @"xs") (ListType ComplexType) [1, 5, 9]
               $ Bind (Proxy @"w") ComplexType (0 :+ 7) EmptyContext
      results <- withJittedViewer jit noAutocolor code $ \(ViewerFunction bind) -> do
        renderBlock <- bind args
        dones <- replicateM 16 $ do
          done <- newEmptyMVar
          _ <- forkIO $ (try @SomeException >=> putMVar done) $ replicateM 50 $
            allocaBytes (3 * 4 * 4) $ \buf -> do
              issues <- renderBlock ViewerArgs
                { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
                , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
                , vaBuffer = buf }
              (issues,) <$> peekArray (3 * 4 * 4) buf
          pure done
        concat <$> mapM (takeMVar >=> either throwIO pure) dones
      length results `shouldBe` 16 * 50
      results `shouldSatisfy` all (== (mempty, greenPixels))

    it "looks points up on a table, with `in`, `table_cell`, `table_point` and `else`" $ withJIT $ \jit -> do
      -- (a 4 x 3 table whose cell (j, k) is centered on (j - 1) - (k - 1) i)
      let env = envProxy (Proxy @(ViewerEnv '[ '("T", 'TableT 2 'RealT) ]))
          src = unlines
            [ "(cj, ck) := table_cell(T, 2 - i)"
            , "(oj, ok) := table_cell(T, 5 + 3 i)"
            , "p := table_point(T, (3, 2))"
            , "color <- if (1 - i) in T and not ((9 + 0 i) in T)"
              ++ " and cj > 2 and cj < 4 and ck > 1 and ck < 3"
              ++ " and oj > 5 and oj < 7 and ok > -3 and ok < -1"
              ++ " and re(p) > 1.9 and re(p) < 2.1 and im(p) > -1.1 and im(p) < -0.9"
              ++ " and T @ point (2 - i) else 0 > 22 and T @ point (9 + 0 i) else -1 < -0.5"
              ++ " then green else red" ]
          greenPixels = concat (replicate 16 (let (r, g, b) = colorToRGB green in [r, g, b]))
      code <- either (fail . show) pure (parseCode env noCommonDefs src)
      t <- maybe (fail "couldn't make the table") pure =<< newTable RealType [4, 3] (0, 0) (1, 1)
      _ <- writeCell RealType t [3, 2] 23
      freezeTable t
      (issues, pixels) <- withJittedViewer jit noAutocolor code $ \vf ->
        allocaBytes (3 * 4 * 4) $ \buf -> do
          issues <- runViewerFunction vf (Bind (Proxy @"T") typeProxy t EmptyContext) ViewerArgs
            { vaPoint = (0, 0), vaOffset = (0, 0), vaStep = (0.1, 0.1), vaPixel = (0.1, 0.1)
            , vaWidth = 4, vaHeight = 4, vaSubsamples = 1
            , vaBuffer = buf }
          (issues,) <$> peekArray (3 * 4 * 4) buf
      issues `shouldBe` mempty
      pixels `shouldBe` greenPixels

type SharedArgsEnv = '[ '("T", 'TableT 2 'RealT), '("xs", 'ListT 'ComplexT), '("w", 'ComplexT) ]

type ToolTestEnv =
  '[ '("msg", 'TextT), '("n", 'IntegerT), '("x", 'RealT), '("z", 'ComplexT)
   , '("pts", 'ListT 'ComplexT), '("legs", 'ListT ('ListT 'ComplexT))
   , '("words", 'ListT 'TextT)
   , '("[internal] iteration count", 'IntegerT)
   , '("[internal] iteration limit", 'IntegerT)
   , '("[internal] stuck", 'BooleanT) ]

-- | Run a tool handler with the given executor, returning everything it drew
-- and the final values of the variables it can set.
runTool :: (DrawSink -> ToolExec) -> String
        -> IO ( [String]
              , (String, Int64, Double)
              , ([Complex Double], [[Complex Double]], [String]) )
runTool exec src = do
  vMsg <- newVariable "start"
  vN   <- newVariable (2 :: Int64)
  vX   <- newVariable (0.01 :: Double)
  vZ   <- newVariable (1 :+ 0.5 :: Complex Double)
  vPts <- newVariable [1 :+ 1, 0 :+ (-2) :: Complex Double]
  vLegs <- newVariable [[0 :+ 0, 1 :+ 0], [], [0 :+ 1 :: Complex Double]]
  vWords <- newVariable ["one", "★"]
  vI   <- newVariable (0 :: Int64)
  vL   <- newVariable (100 :: Int64)
  vS   <- newVariable False
  let ctx :: Context EventArgument_ ToolTestEnv
      ctx = Bind (Proxy @"msg") TextType (mutableVar vMsg)
          $ Bind (Proxy @"n") IntegerType (mutableVar vN)
          $ Bind (Proxy @"x") RealType (mutableVar vX)
          $ Bind (Proxy @"z") ComplexType (mutableVar vZ)
          $ Bind (Proxy @"pts") (ListType ComplexType) (mutableVar vPts)
          $ Bind (Proxy @"legs") (ListType (ListType ComplexType)) (mutableVar vLegs)
          $ Bind (Proxy @"words") (ListType TextType) (mutableVar vWords)
          $ Bind (Proxy @"[internal] iteration count") IntegerType (mutableVar vI)
          $ Bind (Proxy @"[internal] iteration limit") IntegerType (mutableVar vL)
          $ Bind (Proxy @"[internal] stuck") BooleanType (mutableVar vS)
          $ EmptyContext
      env = contextToEnv ctx
  code <- either (fail . show) pure (parseCode env noCommonDefs src)
  events <- newIORef []
  let record e = modifyIORef events (e :)
      sink = DrawSink
        { dsClear  = record "clear"
        , dsStroke = \c -> record ("stroke " ++ show c)
        , dsFill   = \c -> record ("fill " ++ show c)
        , dsPoint  = \p -> record ("point " ++ show p)
        , dsLine   = \p q -> record ("line " ++ show (p, q))
        , dsCircle = \f u r p -> record ("circle " ++ show (f, u, r, p))
        , dsRect   = \f p q -> record ("rect " ++ show (f, p, q))
        , dsWrite  = \t p -> record ("write " ++ show t ++ " at " ++ show p)
        }
  invoker <- exec sink env code
  runHandlerNow (invoker ctx)
  drawn <- reverse <$> readIORef events
  final <- (,,) <$> getDynamic vMsg <*> getDynamic vN <*> getDynamic vX
  lists <- (,,) <$> getDynamic vPts <*> getDynamic vLegs <*> getDynamic vWords
  pure (drawn, final, lists)

-- | For code that doesn't use autocolor.
noAutocolor :: AutocolorLookup
noAutocolor = unsafePerformIO (autocolorLookupFromFunction (\_ _ _ _ -> pure grey))
{-# NOINLINE noAutocolor #-}

-- | A sink that draws nothing.
noDrawing :: DrawSink
noDrawing = DrawSink
  { dsClear = pure (), dsStroke = const (pure ()), dsFill = const (pure ())
  , dsPoint = const (pure ()), dsLine = \_ _ -> pure (), dsCircle = \_ _ _ _ -> pure ()
  , dsRect = \_ _ _ -> pure (), dsWrite = \_ _ -> pure () }

-- | How many times a string occurs in another (overlaps counted).
countOccurrences :: String -> String -> Int
countOccurrences needle = go
  where
    go [] = 0
    go hay@(_ : rest)
      | needle `isPrefixOf` hay = 1 + go rest
      | otherwise = go rest
