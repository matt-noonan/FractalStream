{-# language QuasiQuotes #-}
-- | Removing the code a viewer's results don't need
-- ("Language.Code.DeadCode").
module Language.Code.DeadCodeSpec (spec) where

import Test.Hspec

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Set as Set

import Language.Type
import Language.Code.Syntax
import Language.Code.Parser (parseParsedCode, noCommonDefs)
import Language.Code.Typecheck (expandParsedCode)
import Language.Code.DeadCode
import Language.Value.Syntax
import Language.Value.Typing (strictTypeEnv)
import Language.Value.Builtins (internalIterations, internalStuck, internalIterationLimit
                               , internalEscapeRadius, internalVanishingRadius)
import Actor.Ensemble (checkScript)

import Text.RawString.QQ

-- | The code of a viewer of @z@ (with the configuration values @c@, a
-- complex number, and @m@, an integer), without what its @color@ doesn't
-- need, as an outline ('outline'); or 'Nothing' if nothing was removed.
live :: String -> Maybe [String]
live src = case parseParsedCode noCommonDefs src of
  Left _ -> error "the code doesn't parse"
  Right code -> case expandParsedCode tenv code of
    Left _ -> error "the code doesn't check"
    Right expanded -> outline <$> eliminateDeadCode (Set.singleton "color") expanded
  where
    tenv = strictTypeEnv $ Map.fromList
      [ ("z", ComplexT), ("c", ComplexT), ("m", IntegerT), ("color", ColorT)
      , (internalIterations, IntegerT), (internalStuck, BooleanT)
      , (internalIterationLimit, IntegerT), (internalEscapeRadius, RealT)
      , (internalVanishingRadius, RealT) ]

-- | Each statement's kind and the name it declares or sets, nested
-- statements indented under it (blocks spliced in).
outline :: Stmt -> [String]
outline (Stmt _ node) = case node of
  SBlock body -> concatMap outline body
  SDecl v _ (Syn _ EZero) -> ["decl " ++ v ++ " (zero)"]
  SDecl v _ _ -> ["decl " ++ v]
  SSet v _ -> ["set " ++ v]
  SFun f _ _ -> ["fun " ++ f]
  SIf _ yes no -> "if" : inner yes ++ "else" : inner no
  SLoop _ _ _ body -> "loop" : inner body
  SIterate (PVar _ v) _ _ _ _ -> ["iterate " ++ v]
  SForEach item _ body -> ("for each " ++ item) : inner body
  SPass -> ["pass"]
  _ -> ["other"]
  where inner = map ("  " ++) . outline

spec :: Spec
spec = describe "removing the code a viewer's color doesn't need" $ do

  it "removes a variable nothing reads" $ do
    live [r|
w := z^2 + c
junk := sin(w) + exp(w)
color <- if |w| < 1 then black else white
|] `shouldBe` Just ["decl w", "set color"]

  it "leaves code that has nothing to remove alone" $ do
    live [r|
w := z^2 + c
color <- if |w| < 1 then black else white
|] `shouldBe` Nothing

  it "removes what's only used to work out something dead" $ do
    live [r|
a := z + 1
b := a^2
w := z^2
color <- if |w| < 1 then black else white
|] `shouldBe` Just ["decl w", "set color"]

  it "removes an assignment whose value is overwritten before it's read" $ do
    live [r|
color <- red
w := z^2
color <- if |w| < 1 then black else white
|] `shouldBe` Just ["decl w", "set color"]

  it "removes dead updates inside a loop, and keeps the loop" $ do
    live [r|
dz := 1 + 0i
orbit := [z]
iterate z -> z^2 + c until z escapes
until z escapes:
  dz <- 2 z dz
  orbit <- append(orbit, z)
  z <- z^2 + c
color <- if z escaped then white else black
|] `shouldBe` Just ["iterate z", "loop", "  set z", "set color"]

  it "removes a loop whose body and iteration count are both dead" $ do
    live [r|
w := z
repeat 50 times:
  w <- w^2 + c
color <- if |z| < 1 then black else white
|] `shouldBe` Just ["set color"]

  it "keeps a loop with a dead body whose iteration count is read" $ do
    live [r|
w := z
until |z| > 100:
  w <- w + 1
color <- if iterations > 3 then black else white
|] `shouldBe` Just ["loop", "  pass", "set color"]

  it "removes a derivative nothing reads (with its companions)" $ do
    live [r|
iterate z -> z^2 + c until z escapes
G := log |z| / 2^iterations
dG := diff(G, z)
color <- if z escaped then white else black
|] `shouldBe` Just ["iterate z", "set color"]

  it "keeps a declaration that's assigned again before it's read, starting at zero" $ do
    live [r|
w := sin(z) + cos(z)
if |z| < 1:
  w <- z
else:
  w <- c
color <- if |w| < 1 then black else white
|] `shouldBe` Just ["decl w (zero)", "if", "  set w", "else", "  set w", "set color"]

  it "keeps a declaration whose first value is read on some path" $ do
    live [r|
w := sin(z)
if |z| < 1:
  w <- z
color <- if |w| < 1 then black else white
|] `shouldBe` Nothing

  it "removes an if whose branches do nothing that's needed" $ do
    live [r|
w := z
if |z| < 1:
  w <- 2 w
else:
  w <- w / 2
color <- if |z| < 1 then black else white
|] `shouldBe` Just ["set color"]

  it "keeps what a function reads when it's called, and removes one nothing calls" $ do
    live [r|
s := 2
f(x) := s x
g(x) := x + 1
s <- 3
color <- if |f(z)| < 1 then black else white
|] `shouldBe` Just ["decl s (zero)", "fun f", "set s", "set color"]

  it "keeps a loop's work that a later iteration needs" $ do
    live [r|
a := z
b := z
repeat 10 times:
  a <- b + 1
  b <- a^2
color <- if |a| < 1 then black else white
|] `shouldBe` Nothing

  it "removes a for-each loop that does nothing needed" $ do
    live [r|
xs := [z, z^2, z^3]
total := 0 + 0i
for each x in xs:
  total <- total + x
color <- if |z| < 1 then black else white
|] `shouldBe` Just ["set color"]

  it "keeps a value that uses an autocolor table, even if it's dead" $ do
    live [r|
a := autocolor(1, z)
color <- if |z| < 1 then black else white
|] `shouldBe` Nothing

  it "still reports a mistake in code it would remove" $ do
    checkScript "@viewer \"V\"\njunk := \"a\" + 1\ncolor <- if |z| < 1 then black else white\n"
      `shouldSatisfy` isLeft
    checkScript "@viewer \"V\"\njunk := 1\ncolor <- if |z| < 1 then black else white\n"
      `shouldBe` Right ()
