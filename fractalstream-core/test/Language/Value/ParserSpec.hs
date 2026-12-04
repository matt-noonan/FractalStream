{-# language AllowAmbiguousTypes #-}
module Language.Value.ParserSpec (spec) where

import Test.Hspec

import FractalStream.Prelude

import Language.Type
import Language.Value
import Language.Value.Evaluator
import Data.Color (Color, colorToRGB, rgbToColor, hsvToColor, hslToColor, red, white, black)


import qualified Language.Value.Parser as P
import Data.List (isInfixOf)

parseValue :: EnvironmentProxy env
           -> TypeProxy t
           -> String
           -> Either String (Value '(env, t))
parseValue env ty i = withEnvironment env $ withKnownType ty $
  first (`P.ppFullError` i) (P.parseValue i)

spec :: Spec
spec = do

  describe "when parsing values" $ do

    let eval = fmap (`evaluate` EmptyContext)
        parseI = eval . parseValue endOfDecls IntegerType
        parseF = eval . parseValue endOfDecls RealType
        parseB = eval . parseValue endOfDecls BooleanType

    it "can parse simple arithmetic expressions" $ do
      let parses1 = parseI "(1 + 2) *3+ 4"
          parses2 = parseF "(1.0 + 2) *3.25 + 3.75"
          parses3 = parseI "5 - 3"
          parses4 = parseI "-17"
          parses5 = parseI "-2 * -21"
          parses6 = parseI "6 // 2"
      parses1 `shouldBe` Right 13
      parses2 `shouldBe` Right 13.5
      parses3 `shouldBe` Right 2
      parses4 `shouldBe` Right (-17)
      parses5 `shouldBe` Right 42
      parses6 `shouldBe` Right 3

    it "rejects numbers in scientific notation, explaining how to write \
       \the number (or arithmetic with e) instead" $ do
      let err s = either id (const "parsed") (parseF s)
      err "3.5e-2" `shouldContain` "`3.5e-2` looks like scientific notation"
      err "3.5e-2" `shouldContain` "Write 0.035 (or 3.5 * 10^(-2)) for the number, \
                                    \or add spaces, `3.5 e - 2`, to multiply by e."
      err "1 + 2e5" `shouldContain` "Write 200000 (or 2 * 10^5) for the number."
      err "4.57763671875e-5" `shouldContain` "Write 0.0000457763671875 "
      err "1E+3" `shouldContain` "Write 1000 (or 1 * 10^3) for the number, \
                                  \or add spaces, `1 E + 3`, to multiply by E."
      -- and what the message suggests writing does mean that
      parseF "0.035" `shouldBe` Right 0.035
      (\x -> abs (x - 0.035) < 1e-15) <$> parseF "3.5 * 10^(-2)" `shouldBe` Right True

      parseF "3.5 e - 2" `shouldBe` Right (3.5 * exp 1 - 2)

    it "rejects an integer literal too big to be an integer (it would wrap \
       \around in the compiled backends), saying how to write the real number" $ do
      let errI s = either id (const "parsed") (parseI s)
          errF s = either id (const "parsed") (parseF s)
      errF "2251799813685248 * 2" `shouldContain` "`2251799813685248` is too big for an integer"
      errF "2251799813685248 * 2" `shouldContain` "write `2251799813685248.0`"
      errI "2147483648" `shouldContain` "too big for an integer"
      parseI "2147483647" `shouldBe` Right 2147483647
      parseF "2251799813685248.0" `shouldBe` Right 2251799813685248
      -- (and scientific notation's suggestion for a big number is a real one)
      errF "1e10" `shouldContain` "Write 10000000000.0 (or 1 * 10^10)"

    it "computes an integer power used as a real or complex number as a \
       \real power, so a negative exponent doesn't round it to 0" $ do
      -- (to within an ulp or so: it's computed by C's pow, which on
      -- Windows gives 10^(-2) as 0.010000000000000002)
      let near expected x = abs (x - expected) < 1e-15
      near 0.01 <$> parseF "10^(-2)" `shouldBe` Right True
      parseF "1 / 2^(-1)" `shouldBe` Right 2
      parseF "(-2)^3" `shouldBe` Right (-8)
      (\(re :+ im) -> near 0.01 re && im == 0) <$> eval (parseValue endOfDecls ComplexType "10^(-2)")
        `shouldBe` Right True
      -- an integer power that stays an integer is unchanged
      parseI "2^10" `shouldBe` Right 1024

    it "makes a power of integers real when its exponent is a negative constant" $ do
      let near expected x = abs (x - expected) < 1e-15
          isReal = either (const False) (const True) . parseF
      near 0.01 <$> parseF "10^(-2)" `shouldBe` Right True
      near 0.25 <$> parseF "2^(1 - 3)" `shouldBe` Right True
      -- as part of a larger expression too, not just where a real is wanted
      near (-0.24999998) <$> parseF "2 * 10^(-8) - 0.25" `shouldBe` Right True
      near 1e-10 <$> parseF "1 * 10^(-10)" `shouldBe` Right True
      isReal "(10^(-8) : R)" `shouldBe` True
      -- so it can't be used as an integer
      parseI "2^(-1)" `shouldSatisfy` either ("this power is a real number" `isInfixOf`) (const False)
      -- but a power of integers with any other exponent is an integer
      parseI "2^(3 - 1)" `shouldBe` Right 4
      parseI "(-2)^3" `shouldBe` Right (-8)

    it "still reads e next to a number, with no exponent, as Euler's number" $ do

      parseF "2e" `shouldBe` Right (2 * exp 1)
      parseF "2e - 1" `shouldBe` Right (2 * exp 1 - 1)
      parseF "2 e-1" `shouldBe` Right (2 * exp 1 - 1)
      (\x -> abs (x - 2 * exp 2) < 1e-9) <$> parseF "2e^2" `shouldBe` Right True


    it "can parse tuples" $ do

      let ty = Pair2Type IntegerType IntegerType
          parses = parseValue EmptyEnvProxy ty "(1 + 2, 3 * 4)"
      eval parses `shouldBe` Right (Pair2 3 12)

    it "parses argument lists of any length unambiguously" $ do
      let evalAt :: forall t. KnownType t => TypeProxy t -> String -> Either String (HaskellType t)
          evalAt ty = fmap (`evaluate` EmptyContext) . parseValue EmptyEnvProxy ty
      evalAt TextType "text(\"a\", 1, \"b\", 2.5)" `shouldBe` Right "a1b2.5"
      evalAt (ListType IntegerType) "join([1], [2, 3], [4])" `shouldBe` Right [1, 2, 3, 4]
      -- escape sequences in text literals
      evalAt TextType "\"a\\\"b\\\\c\\nd\"" `shouldBe` Right "a\"b\\c\nd"
      -- a text box's input is the text itself, quotes and all
      either (const Nothing) (Just . (`evaluate` EmptyContext))
             (P.parseInputValue @'[] @'TextT "★ \"x\" \\")
        `shouldBe` Just "★ \"x\" \\"
      -- a pair argument still works, in parentheses
      evalAt TextType "text(\"p\", if true then \"x\" else \"y\", \"q\")" `shouldBe` Right "pxq"

    it "parses with expected precedence" $ do
      let parses1 = parseI "1 + 2 * 3 + 4"
          parses2 = parseI "1 + 12 // 2 * 3"
          parses3 = parseI "1 - 2 - 3"
          parses4 = parseI "1 - 4 // 2 - 3"
          parses5 = parseI "5 - 3 + 4 - 2 + 1"
          parses6 = parseI "--10 + ---6"
      parses1 `shouldBe` Right 11
      parses2 `shouldBe` Right 19
      parses3 `shouldBe` Right (-4)
      parses4 `shouldBe` Right (-4)
      parses5 `shouldBe` Right 5
      parses6 `shouldBe` Right 4

    it "parses exponential towers with the correct associativity" $ do
      parseI "3 ^ 2 ^ 3" `shouldBe` Right 6561
      parseI "(3 ^ 2) ^ 3" `shouldBe` Right 729

    it "parses superscripts as exponents" $ do
      parseI "3² + 1" `shouldBe` Right 10
      parseI "2¹⁰" `shouldBe` Right 1024
      parseF "2.0⁻¹" `shouldBe` Right 0.5
      -- a negative power of an integer is real
      parseF "2⁻¹" `shouldBe` Right 0.5
      parseI "2⁻¹" `shouldSatisfy` either ("this power is a real number" `isInfixOf`) (const False)


    it "parses chains of `and`s, or of `or`s" $ do
      parseB "true and true and false" `shouldBe` Right False
      parseB "false or false or true" `shouldBe` Right True
      parseB "not true or false or not false" `shouldBe` Right True

    it "parses `and`s and `or`s mixed with parentheses" $ do
      parseB "(true or false) and false" `shouldBe` Right False
      parseB "true or (false and false)" `shouldBe` Right True
      parseB "not (true or false) and not false" `shouldBe` Right False
      parseB "(true and false) or (false and true) or true" `shouldBe` Right True

    it "asks for parentheses when `and`s and `or`s are mixed without them" $
      forM_ [ "true or false and false", "true and false or true"
            , "not true or false and not false"
            , "true and true and false or true or false" ] $ \src ->
        parseB src `shouldSatisfy` either ("can't be mixed without parentheses" `isInfixOf`) (const False)

    it "parses if/then/else expressions with expected precedence" $ do
      let parses1 = parseI "if true and false then 1 + 2 else 4 * 5"
          parses2 = parseI "if false then 1 else if true then 2 else 3"
      parses1 `shouldBe` Right 20
      parses2 `shouldBe` Right 2

    it "parses function applications" $ do
      let parses1 = parseF "exp (log 17)"
          parses2 = parseF "exp log(17)"
          parses3 = parseF "exp(log(17)) - cos pi"
      parses1 `shouldBe` Right 17
      parses2 `shouldBe` Right 17
      parses3 `shouldBe` Right 18

    it "parses absolute value bars" $ do
      let parses0 = parseF "|3|"
          parses1 = parseF "|-3| + | 5 - 6|"
          parses2 = parseF "||-1||"
          parses3 = parseF "log |-e|"
      parses0 `shouldBe` Right 3
      parses1 `shouldBe` Right 4
      parses2 `shouldBe` Right 1
      parses3 `shouldBe` Right 1

  describe "when reading back a value's displayed form" $ do

    let roundTrip :: forall t. KnownType t => TypeProxy t -> HaskellType t -> Either String (HaskellType t)
        roundTrip ty v =
          let shown = toUserString ty v
          in bimap (`P.ppFullError` shown) (`evaluate` EmptyContext)
                   (P.parseInputValue @'[] @t shown)

    it "reads back lists of numbers" $ do
      roundTrip (ListType ComplexType) [1 :+ 2, 3 :+ 0, 0 :+ (-1)]
        `shouldBe` Right [1 :+ 2, 3 :+ 0, 0 :+ (-1)]
      roundTrip (ListType IntegerType) [] `shouldBe` Right []

    it "reads back lists of lists" $ do
      let legs = [[1 :+ 2, 0.25 :+ 0], [], [0 :+ (-1)]]
      roundTrip (ListType (ListType ComplexType)) legs `shouldBe` Right legs
      roundTrip (ListType (ListType RealType)) [] `shouldBe` Right []

    it "reads back lists of text" $
      roundTrip (ListType TextType) ["a", "say \"hi\"", ""]
        `shouldBe` Right ["a", "say \"hi\"", ""]

  describe "when using common notational quirks" $ do

    let eval = fmap (`evaluate` EmptyContext)
        parseI = eval . parseValue EmptyEnvProxy IntegerType
        parseF = eval . parseValue EmptyEnvProxy RealType

    it "parses concatenation as function application" $ do
      let parses1 = parseF "cos pi"
          parses2 = parseF "exp exp 0"
      parses1 `shouldBe` Right (-1)
      parses2 `shouldBe` Right (exp 1)

    it "also parses concatenation as multiplication" $ do
      let parses1 = parseI "(1 + 2) 3 4"
          parses2 = parseF "2 cos pi"
          parses3 = parseF "cos 2 pi"
          parses4 = parseF "cos(2) * pi  - cos (2 pi)"
          parses5 = parseF "3 cos 2 sin 1"
          parses6 = parseF "3 2^2"
          parses7 = parseF "2-3" -- this should become subtraction, not 2 * -3!
      parses1 `shouldBe` Right 36
      parses2 `shouldBe` Right (-2)
      parses3 `shouldBe` Left (unlines
          [ "  cos 2 pi"
          , "  ^^^^^"
          , ""
          , "A function applied without parentheses, like `sin x`, can only be followed by other functions in a product, since `sin x y` could mean sin(x y) or sin(x) y: write `sin(x) y` (or `sin(x y)`)."])
      parses4 `shouldBe` Right (cos 2 * pi - 1)
      parses5 `shouldBe` Right (3 * cos 2 * sin 1)
      parses6 `shouldBe` Right 12
      parses7 `shouldBe` Right (-1)

    it "takes a function applied in parentheses as a factor anywhere in a product" $ do
      parseF "sin(1) 2" `shouldBe` Right (sin 1 * 2)
      parseF "2 sin(1) 3" `shouldBe` Right (2 * sin 1 * 3)
      parseF "cos(1) sin(2) 3" `shouldBe` Right (cos 1 * sin 2 * 3)
      parseF "sin(1)^2 3" `shouldBe` Right (sin 1 ^ (2 :: Int) * 3)
      parseF "sin(1) (2 + 1)" `shouldBe` Right (sin 1 * 3)
      parseF "mod(7, 4) 2" `shouldBe` Right 6
      -- (without parentheses, a function's argument is one atom, as before)
      parseF "sin cos 1" `shouldBe` Right (sin (cos 1))
      parseF "2 sin 1 cos 2" `shouldBe` Right (2 * sin 1 * cos 2)

    it "rejects what a function without parentheses would make ambiguous" $ do
      parseF "sin 1 2" `shouldSatisfy` either (isInfixOf "`sin(x) y` (or `sin(x y)`)") (const False)
      parseF "sin 1^2" `shouldSatisfy` either (isInfixOf "could mean (sin x)^2 or sin(x^2)") (const False)

    it "parses a power before a function as multiplication" $ do
      parseF "2^2 sin 1" `shouldBe` Right (4 * sin 1)
      parseF "2² sin(1)" `shouldBe` Right (4 * sin 1)
      parseF "3 2² cos(1) sin(1)" `shouldBe` Right (3 * 4 * cos 1 * sin 1)
      parseF "2^cos(0) sin(1)" `shouldBe` Right (2 * sin 1)

    it "takes an exponent that starts with a minus" $ do
      parseF "2^-2" `shouldBe` Right 0.25
      parseF "2^- 2" `shouldBe` Right 0.25
      parseF "2^-(1 + 1)" `shouldBe` Right 0.25
      parseF "2^-cos pi" `shouldBe` Right 2
      parseF "2^-cos(pi)" `shouldBe` Right 2
      -- (the minus binds as tightly as the exponent: x^-2 y is x^(-2) y)
      parseF "2^-1 3" `shouldBe` Right 1.5
      parseF "2 2^-1 3" `shouldBe` Right 3
      parseF "1 - 2^-1" `shouldBe` Right 0.5
      parseF "2^-1 + 1" `shouldBe` Right 1.5
      parseF "4^-2^-1" `shouldBe` Right 0.5     -- 4^(-(2^(-1)))
      parseF "2^-2^2" `shouldBe` Right 0.0625   -- 2^(-(2^2))
      -- (a minus before the base is as before: -2^2 is -(2^2))
      parseF "-2^2" `shouldBe` Right (-4)
      parseF "-2^-1" `shouldBe` Right (-0.5)

    it "takes a minus before a product that ends in a function without parentheses" $ do
      parseF "-2 cos pi" `shouldBe` Right 2
      parseF "-2 cos 0" `shouldBe` Right (-2)
      parseF "1 + -2 cos 0" `shouldBe` Right (-1)
      parseF "1 - 2 cos 0" `shouldBe` Right (-1)
      parseF "(-2 cos 0)" `shouldBe` Right (-2)
      parseF "-3 2 cos 0" `shouldBe` Right (-6)
      parseF "-2^2 cos 0" `shouldBe` Right (-4)
      parseF "-2 sin 1 cos 2" `shouldBe` Right (-(2 * sin 1 * cos 2))
      parseF "-cos 0" `shouldBe` Right (-1)

  describe "when parsing parameterized values" $ do

    let env = declare @"x" IntegerType $ endOfDecls
        ctx x = Bind (Proxy @"x") IntegerType x EmptyContext
        parseI1 s x = fmap (`evaluate` (ctx x)) (parseValue env IntegerType s)
        envC = declare @"x" RealType
             $ declare @"y" RealType
             $ endOfDecls
        ctxC x y = Bind (Proxy @"x") RealType x
                 $ Bind (Proxy @"y") RealType y
                 $ EmptyContext
        envC' = declare @"z" ComplexType
              $ declare @"r" RealType
              $ endOfDecls
        ctxC' z r = Bind (Proxy @"z") ComplexType z
                  $ Bind (Proxy @"r") RealType r
                  $ EmptyContext
        parseCR s x y = fmap (`evaluate` (ctxC x y)) (parseValue envC ComplexType s)
        parseBC s z r = fmap (`evaluate` (ctxC' z r)) (parseValue envC' BooleanType s)

    it "parses expressions with variables in the environment" $ do
      let parses1 = parseI1 "(1 + x) *3 + 4"
          parses2 = parseI1 "x x + 1"
          parses3 = parseBC "re(z) re(z) + im(z) im(z) < r^2"
          parses4 = parseI1 "x² + 1"
          parses5 = parseI1 "-2 x + 5"
          parses6 = parseCR "x^2 y^2"
      parses1 0    `shouldBe` Right 7
      parses1 (-1) `shouldBe` Right 4
      parses2 2    `shouldBe` Right 5
      parses3 (1 :+ 2) 2 `shouldBe` Right False
      parses3 (1 :+ 2) 3 `shouldBe` Right True
      parses4 3 `shouldBe` Right 10
      parses5 2 `shouldBe` Right 1
      parses6 2 3 `shouldBe` Right 36

    it "will not parse an unbound variable" $ do
      let parses1 = parseI1 "(1 + y) *3 + 4"
      parses1 0 `shouldBe` Left (unlines
        [ "  (1 + y) *3 + 4"
        , "       ^"
        , ""
        , "No variable named y is defined here." ])

    it "will not parse a variable at the wrong type" $ do
      let parses1 = parseI1 "if x and false then 1 else 2"
      parses1 0 `shouldBe` Left (unlines
        [ "  if x and false then 1 else 2"
        , "     ^"
        , ""
        , "I expected a truth value here, but x is an integer."])

    it "can coerce values of compatible types" $ do
      let parses1 = parseI1 "if (pi ≡ x) then 1 else 0"
          parses2 = parseI1 "if (x ≡ pi) then 1 else 0"
          parses3 = parseCR "x + y i"
          parses4 = pprint <$> parseValue endOfDecls RealType "1 + 2"
      parses1 0 `shouldBe` Right 0
      parses2 0 `shouldBe` Right 0
      parses3 1 2 `shouldBe` Right (1 :+ 2)
      parses4 `shouldBe` Right "(1 + 2):R"

  describe "when parsing boolean-valued operations" $ do
    let env = declare @"x" IntegerType
            $ declare @"y" RealType
            $ declare @"z" ComplexType
            $ endOfDecls
        ctx x y z = Bind (Proxy @"x") IntegerType x
                  $ Bind (Proxy @"y") RealType y
                  $ Bind (Proxy @"z") ComplexType z
                  $ EmptyContext
        parseB1 s x y z = fmap (`evaluate` (ctx x y z))
          (parseValue env BooleanType s)

    it "can parse equalities" $ do
      let parses1 = parseB1 "exp log 2 ≡ log exp 2"
          parses2 = parseB1 "1 + 2 + 3 = 2 * 3"
      parses1 1 2 3 `shouldBe` Right True
      parses2 0 0 0 `shouldBe` Right True

    it "can parse inequalities" $ do
      let parses1 = parseB1 "3 x < 5"
      let parses2 = parseB1 "3 x > 5"
      let parses3 = parseB1 "3 x <= 6"
      let parses4 = parseB1 "3 x >= 6"

      parses1 1 0 0 `shouldBe` Right True
      parses1 2 0 0 `shouldBe` Right False
      parses2 1 0 0 `shouldBe` Right False
      parses2 2 0 0 `shouldBe` Right True
      parses3 1 0 0 `shouldBe` Right True
      parses3 2 0 0 `shouldBe` Right True
      parses3 3 0 0 `shouldBe` Right False
      parses4 1 0 0 `shouldBe` Right False
      parses4 2 0 0 `shouldBe` Right True
      parses4 3 0 0 `shouldBe` Right True

  describe "when parsing hsv and hsl colors" $ do

    let parseC = fmap (`evaluate` EmptyContext) . parseValue EmptyEnvProxy ColorType
        hues = [-1.3, -0.25, 0, 0.1, 0.15, 1 / 6, 0.3, 0.5, 0.62, 0.8, 0.99, 1, 2.4]
        amounts = [-0.5, 0, 0.2, 0.5, 0.75, 1, 1.5]
        call f h a b = f ++ "(" ++ show h ++ ", " ++ show a ++ ", " ++ show b ++ ")"
        -- (hsvToColor computes the same color a different way, so may round
        -- a channel the other way)
        within1 :: Color -> Color -> Bool
        within1 c1 c2 =
          let (r1, g1, b1) = colorToRGB c1
              (r2, g2, b2) = colorToRGB c2
              d x y = abs (fromIntegral x - fromIntegral y :: Int)
          in maximum [d r1 r2, d g1 g2, d b1 b2] <= 1
        clamp01 = max 0 . min 1 :: Double -> Double

    it "gives the colors Data.Color does" $ do
      forM_ hues $ \h -> forM_ amounts $ \a -> forM_ amounts $ \b -> do
        parseC (call "hsl" h a b) `shouldBe` Right (hslToColor (h, a, b))
        parseC (call "hsv" h a b) `shouldSatisfy` either (const False)
          (within1 (hsvToColor (h, clamp01 a, clamp01 b)))

    it "gives the expected colors" $ do
      parseC "hsv(0, 1, 1)" `shouldBe` Right red
      -- rgb clamps its components to [0, 1] (NaN counts as 0)
      parseC "rgb(1.2, -0.5, 300 / 255)" `shouldBe` Right (rgbToColor (255, 0, 255))
      parseC "rgb(0 / 0, 1, 0)" `shouldBe` Right (rgbToColor (0, 255, 0))
      parseC "hsv(0, 1, 0 / 0)" `shouldBe` Right black
      parseC "hsv(1/3, 1, 1)" `shouldBe` Right (rgbToColor (0, 255, 0))
      parseC "hsv(2/3, 1, 1)" `shouldBe` Right (rgbToColor (0, 0, 255))
      parseC "hsv(0.37, 0, 1)" `shouldBe` Right white
      parseC "hsv(0.37, 1, 0)" `shouldBe` Right black
      parseC "hsl(1, 1, 0.5)" `shouldBe` Right red
      parseC "hsl(0.5, 1, 0.5)" `shouldBe` Right (rgbToColor (0, 255, 255))
      parseC "hsl(0.2, 1, 1)" `shouldBe` Right white
      parseC "hsl(0.2, 1, 0)" `shouldBe` Right black
      parseC "hsl(0, 1, 0.75)" `shouldBe` Right (rgbToColor (255, 128, 128))

    it "can be used inside other colors" $ do
      parseC "blend(0.5, hsl(2/3, 1, 0.5), hsv(0, 1, 1))"
        `shouldBe` parseC "blend(0.5, blue, red)"
      parseC "cycle(0.25, hsl(0, 0, 0), hsv(1/2 + 1/2, 1, 1))"
        `shouldBe` parseC "blend(0.5, black, red)"

    it "take any expression as an argument, but a pair" $ do
      parseC "blend(if 1 > 2 then 0.0 else 1.0, blue, red)" `shouldBe` Right red
      parseC "rgb(1, 0, if 1 < 2 then 1 else 0)" `shouldBe` Right (rgbToColor (255, 0, 255))
      parseC "blend(mod(if true then 3 else 2, 2) / 2, blue, red)" `shouldBe` parseC "blend(0.5, blue, red)"
      parseC "invert dark white" `shouldBe` parseC "invert (dark white)"

  describe "when using keywords that require special variables" $ do

    let ctx :: Complex Double -> Double -> Double -> Double
            -> Context HaskellValue VanishEscapeEnv
        ctx z x big tiny
            = Bind (Proxy @"z") ComplexType z
            $ Bind (Proxy @"x") RealType    x
            $ Bind (Proxy @"[internal] escape radius") RealType big
            $ Bind (Proxy @"[internal] vanishing radius") RealType tiny
            $ EmptyContext
        test z x big tiny input =
            let c = ctx z x big tiny
            in (evaluateInContext @_ @'BooleanT $ ctx z x big tiny)
               <$> first (`P.ppFullError` input) (withEnvironment (contextToEnv c)
                                                  $ P.parseValue input)

    it "Can use the escape radius and vanishing radius comparisons" $ do
      test 1 0    2 0.1 "z escapes" `shouldBe` Right False
      test 3 0    2 0.1 "z escapes" `shouldBe` Right True
      test 1 1.01 2 0.1 "|z| - x vanishes" `shouldBe` Right True
      test 1 1.01 2 0.1 "z + x escapes" `shouldBe` Right True

    it "Can use the vanishing radius during comparisons" $ do
      test 1 1 2 0.1 "x = x + 0.01" `shouldBe` Right True
      test 1 1 2 0.1 "x ≡ x + 0.01" `shouldBe` Right False


type VanishEscapeEnv = '("z", 'ComplexT) ':
                       '("x", 'RealT) ':
                       '("[internal] escape radius", 'RealT) ':
                       '("[internal] vanishing radius", 'RealT) ': '[]
