{-# language OverloadedStrings, UndecidableInstances #-}
module Language.Type
  ( FSType(..)
  , AutocolorMode(..)
  , autocolorModeName
  , autocolorModeCode
  , type HaskellType
  , SomeHaskellType(..)
  , Scalar(..)
  , TypeProxy(..)
  , TypeProxies(..)
  , typeProxiesToList
  , typeProxiesList
  , withTypes
  , KnownTypes(..)
  , withKnownTypes
  , HTuple(..)
  , Elem(..)
  , elemType
  , partIndex
  , withElem
  , hget
  , hbuild
  , pattern Pair2
  , pattern Pair2Type
  , HomPointT
  , partsOf
  , valueParts
  , SomeType(..)
  , sameHaskellType
  , Int64
  , Symbol
  , Complex(..)
  , pattern Boolean_
  , pattern Integer_
  , pattern Real_
  , pattern Complex_
  , pattern Rational_
  , pattern Color_
  , showType
  , showValue
  , ppType
  , toUserString
  , quoteText
  , KnownType(..)
  , withKnownType
  , withType
  , typeToFS
  , Table
  , SNat
  ) where

import FractalStream.Prelude
import Text.Printf
import Data.List (intersperse)

import Data.Color (Color, colorToRGB)
import Language.Table.Buffer (Table)
import qualified GHC.TypeNats as TN
import Data.Type.Equality (testEquality)

data FSType
  = VoidT
  | BooleanT
  | IntegerT
  | RealT
  | ComplexT
  | RationalT
  | TupleT [FSType]
    -- ^ A tuple of two or more parts: @(a, b, c)@ is a 'TupleT' of three,
    -- and @(a, (b, c))@ one of two, whose second part is a tuple of two.
  | ColorT
  | ImageT
  | ListT FSType
  | TableT Natural FSType
    -- ^ A table of the given number of dimensions.
  | TextT
  | ProjectiveT
    -- ^ ℙ¹, the projective line: a point @[a : b]@, its homogeneous
    -- coordinates only defined up to scale. Only the typing pass knows it:
    -- it's made into a pair of complex numbers before elaboration (see
    -- "Language.Code.Projective"), so it has no 'TypeProxy' of its own.
  | ExtComplexT
    -- ^ Ĉ, the extended complex numbers (the Riemann sphere): ℙ¹ with
    -- arithmetic, and @∞@. Like 'ProjectiveT', only the typing pass knows
    -- it.
  deriving (Eq, Ord, Show, Read)

-- | Constant values for scalar types
type family HaskellType (t :: FSType) :: Type where
  HaskellType 'BooleanT   = Bool
  HaskellType 'IntegerT   = Int64
  HaskellType 'RealT      = Double
  HaskellType 'ComplexT   = Complex Double
  HaskellType 'RationalT  = (Int64, Int64)
  HaskellType 'ColorT     = Color
  HaskellType ('TupleT ts) = HTuple ts
  HaskellType 'VoidT      = ()
  HaskellType 'ImageT     = Int
  HaskellType ('ListT x)  = [HaskellType x]
  HaskellType ('TableT n x) = Table
  HaskellType 'TextT      = String

-- | A tuple's value: a value for each of its parts.
data HTuple (ts :: [FSType]) where
  HNil  :: HTuple '[]
  HCons :: HaskellType t -> HTuple ts -> HTuple (t ': ts)

-- | A part of a tuple, by its type and where it is: the first part, or a
-- part of the rest.
data Elem (t :: FSType) (ts :: [FSType]) where
  Here  :: Elem t (t ': ts)
  There :: Elem t ts -> Elem t (u ': ts)

-- | The type of a part of a tuple.
elemType :: TypeProxies ts -> Elem t ts -> TypeProxy t
elemType ps e = case e of
  Here -> case ps of TCons t _ -> t
  There e' -> case ps of TCons _ rest -> elemType rest e'

-- | Where a part is in its tuple, from 0.
partIndex :: Elem t ts -> Int
partIndex = \case
  Here -> 0
  There e -> 1 + partIndex e

-- | The k-th part of a tuple (from 0), if it has one.
withElem :: TypeProxies ts -> Int -> (forall t. KnownType t => Elem t ts -> TypeProxy t -> r) -> Maybe r
withElem ps k f = case ps of
  TNil -> Nothing
  TCons t rest
    | k == 0 -> Just (f Here t)
    | otherwise -> withElem rest (k - 1) (\e t' -> f (There e) t')

-- | A part of a tuple's value.
hget :: Elem t ts -> HTuple ts -> HaskellType t
hget e v = case e of
  Here -> case v of HCons x _ -> x
  There e' -> case v of HCons _ rest -> hget e' rest

-- | A point as its homogeneous coordinates @[a : b]@: how points of the
-- Riemann sphere (and drawing commands' points) are held.
type HomPointT = 'TupleT '[ 'ComplexT, 'ComplexT ]

-- | A tuple's value, from a value for each part's type.
hbuild :: (forall t. TypeProxy t -> HaskellType t) -> TypeProxies ts -> HTuple ts
hbuild f = \case
  TNil -> HNil
  TCons t rest -> HCons (f t) (hbuild f rest)

-- | A tuple of two.
pattern Pair2 :: HaskellType a -> HaskellType b -> HTuple '[a, b]
pattern Pair2 x y = HCons x (HCons y HNil)
{-# COMPLETE Pair2 #-}

pattern Pair2Type :: () => (KnownType a, KnownType b, t ~ 'TupleT '[a, b]) => TypeProxy a -> TypeProxy b -> TypeProxy t
pattern Pair2Type a b = TupleType (TCons a (TCons b TNil))

-- (a tuple's value shows as a Haskell tuple does)
class ShowParts ts where showParts :: HTuple ts -> [ShowS]
instance ShowParts '[] where showParts HNil = []
instance (Show (HaskellType t), ShowParts ts) => ShowParts (t ': ts) where
  showParts (HCons x xs) = shows x : showParts xs
instance ShowParts ts => Show (HTuple ts) where
  showsPrec _ v = showChar '(' . foldr (.) id (intersperse (showString ",") (showParts v)) . showChar ')'

instance Eq (HTuple '[]) where _ == _ = True
instance (Eq (HaskellType t), Eq (HTuple ts)) => Eq (HTuple (t ': ts)) where
  HCons a as == HCons b bs = a == b && as == bs

data SomeHaskellType where
  SomeHaskellType :: forall t. TypeProxy t -> HaskellType t -> SomeHaskellType

instance Show SomeHaskellType where show (SomeHaskellType t v) = showValue t v

-- | Constant values for scalar types. Match on the
-- first argument to make the type of the second argument
-- known.
data Scalar (t :: FSType) where
  Scalar :: forall t. TypeProxy t -> HaskellType t -> Scalar t

instance Eq (Scalar t) where
  Scalar t x == Scalar _ y = case t of
    BooleanType  -> x == y
    IntegerType  -> x == y
    RealType     -> x == y
    ComplexType  -> x == y
    RationalType -> x == y
    ColorType    -> x == y
    TupleType ts -> eqParts ts x y
    VoidType     -> x == y
    ImageType    -> x == y
    ListType it  -> map (Scalar it) x == map (Scalar it) y
    TableType{}  -> x == y
    TextType     -> x == y

instance Ord (Scalar t) where
  compare (Scalar t x) (Scalar _ y) = case t of
    BooleanType  -> compare x y
    IntegerType  -> compare x y
    RealType     -> compare x y
    ComplexType  -> compare (realPart x, imagPart x) (realPart y, imagPart y)
    RationalType -> compare x y
    ColorType    -> compare x y
    TupleType ts -> compareParts ts x y
    VoidType     -> compare x y
    ImageType    -> compare x y
    ListType it  -> compare (map (Scalar it) x) (map (Scalar it) y)
    TableType{}  -> compare x y
    TextType     -> compare x y

eqParts :: TypeProxies ts -> HTuple ts -> HTuple ts -> Bool
eqParts ts x y = case ts of
  TNil -> True
  TCons t rest -> case (x, y) of
    (HCons a as, HCons b bs) -> Scalar t a == Scalar t b && eqParts rest as bs

compareParts :: TypeProxies ts -> HTuple ts -> HTuple ts -> Ordering
compareParts ts x y = case ts of
  TNil -> EQ
  TCons t rest -> case (x, y) of
    (HCons a as, HCons b bs) -> compare (Scalar t a) (Scalar t b) <> compareParts rest as bs

sameHaskellType :: TypeProxy t1 -> TypeProxy t2 -> Maybe (t1 :~: t2)
sameHaskellType v1 v2 = case v1 of
  BooleanType  -> case v2 of { BooleanType  -> Just Refl; _ -> Nothing }
  IntegerType  -> case v2 of { IntegerType  -> Just Refl; _ -> Nothing }
  RealType     -> case v2 of { RealType     -> Just Refl; _ -> Nothing }
  ComplexType  -> case v2 of { ComplexType  -> Just Refl; _ -> Nothing }
  RationalType -> case v2 of { RationalType -> Just Refl; _ -> Nothing }
  ColorType    -> case v2 of { ColorType    -> Just Refl; _ -> Nothing }
  VoidType     -> case v2 of { VoidType     -> Just Refl; _ -> Nothing }
  ImageType    -> case v2 of { ImageType    -> Just Refl; _ -> Nothing }
  TextType     -> case v2 of { TextType     -> Just Refl; _ -> Nothing }
  TupleType xs -> case v2 of
    TupleType xs' -> case sameTypes xs xs' of
      Just Refl -> Just Refl
      Nothing   -> Nothing
    _ -> Nothing
  ListType x -> case v2 of
    ListType x' -> case sameHaskellType x x' of
      Just Refl -> Just Refl
      Nothing   -> Nothing
    _ -> Nothing
  TableType n x -> case v2 of
    TableType n' x' -> case (,) <$> testEquality n n' <*> sameHaskellType x x' of
      Just (Refl, Refl) -> Just Refl
      Nothing           -> Nothing
    _ -> Nothing

sameTypes :: TypeProxies ts -> TypeProxies ts' -> Maybe (ts :~: ts')
sameTypes a b = case (a, b) of
  (TNil, TNil) -> Just Refl
  (TCons x xs, TCons y ys) -> case (,) <$> sameHaskellType x y <*> sameTypes xs ys of
    Just (Refl, Refl) -> Just Refl
    Nothing -> Nothing
  _ -> Nothing

-- | Singleton values reflecting the type-level parameter @t@.
data TypeProxy (t :: FSType) where
  BooleanType  :: TypeProxy 'BooleanT
  IntegerType  :: TypeProxy 'IntegerT
  RealType     :: TypeProxy 'RealT
  ComplexType  :: TypeProxy 'ComplexT
  RationalType :: TypeProxy 'RationalT
  ColorType    :: TypeProxy 'ColorT
  TupleType    :: KnownTypes ts => TypeProxies ts -> TypeProxy ('TupleT ts)
  VoidType     :: TypeProxy 'VoidT
  ImageType    :: TypeProxy 'ImageT
  ListType     :: KnownType x => TypeProxy x -> TypeProxy ('ListT x)
  TableType    :: KnownType x => SNat n -> TypeProxy x -> TypeProxy ('TableT n x)
  TextType     :: TypeProxy 'TextT

-- | The types of a tuple's parts.
data TypeProxies (ts :: [FSType]) where
  TNil  :: TypeProxies '[]
  TCons :: (KnownType t, KnownTypes ts) => TypeProxy t -> TypeProxies ts -> TypeProxies (t ': ts)

-- | Something for each part's type.
typeProxiesList :: (forall t. TypeProxy t -> r) -> TypeProxies ts -> [r]
typeProxiesList f = \case
  TNil -> []
  TCons t rest -> f t : typeProxiesList f rest

typeProxiesToList :: TypeProxies ts -> [FSType]
typeProxiesToList = \case
  TNil -> []
  TCons t rest -> typeToFS t : typeProxiesToList rest

class KnownTypes (ts :: [FSType]) where typeProxies :: TypeProxies ts
instance KnownTypes '[] where typeProxies = TNil
instance (KnownType t, KnownTypes ts) => KnownTypes (t ': ts) where
  typeProxies = TCons (typeProxy @t) (typeProxies @ts)

withKnownTypes :: TypeProxies ts -> (KnownTypes ts => a) -> a
withKnownTypes ps k = case ps of
  TNil -> k
  TCons _ _ -> k

-- | The types of a tuple's parts, from theirs.
withTypes :: forall a. [FSType] -> (forall ts. KnownTypes ts => TypeProxies ts -> a) -> a
withTypes ts k = case ts of
  [] -> k TNil
  t : rest -> withType t $ \ty -> withTypes rest $ \tys -> k (TCons ty tys)

data SomeType where
  SomeType :: forall t. TypeProxy t -> SomeType

instance Show SomeType where
  show (SomeType t) = showType t

instance Eq SomeType where
  SomeType t1 == SomeType t2 = maybe False (const True) (sameHaskellType t1 t2)

class KnownType (t :: FSType)   where typeProxy :: TypeProxy t
instance KnownType 'BooleanT  where typeProxy = BooleanType
instance KnownType 'IntegerT  where typeProxy = IntegerType
instance KnownType 'RealT     where typeProxy = RealType
instance KnownType 'ComplexT  where typeProxy = ComplexType
instance KnownType 'RationalT where typeProxy = RationalType
instance KnownType 'ColorT    where typeProxy = ColorType
instance KnownType 'VoidT     where typeProxy = VoidType
instance KnownType 'ImageT    where typeProxy = ImageType
instance KnownType 'TextT     where typeProxy = TextType
instance KnownType x => KnownType ('ListT x) where
  typeProxy = ListType (typeProxy @x)
instance (KnownNat n, KnownType x) => KnownType ('TableT n x) where
  typeProxy = TableType natSing (typeProxy @x)
instance KnownTypes ts => KnownType ('TupleT ts) where
  typeProxy = TupleType (typeProxies @ts)

withKnownType :: TypeProxy t -> (KnownType t => a) -> a
withKnownType ty k = case ty of
  BooleanType  -> k
  IntegerType  -> k
  RealType     -> k
  ComplexType  -> k
  RationalType -> k
  ColorType    -> k
  VoidType     -> k
  ImageType    -> k
  TextType     -> k
  TupleType {} -> k
  ListType {}  -> k
  TableType n _ -> withKnownNat n k

withType :: forall a. FSType -> (forall ty. KnownType ty => TypeProxy ty -> a) -> a
withType t k = case t of
  VoidT    -> k VoidType
  BooleanT -> k BooleanType
  IntegerT -> k IntegerType
  RealT    -> k RealType
  ComplexT -> k ComplexType
  ColorT   -> k ColorType
  ImageT   -> k ImageType
  TextT    -> k TextType
  ListT lt -> withType lt $ \ty -> k (ListType ty)
  TableT n lt -> withType lt $ \ty -> TN.withSomeSNat n $ \sn -> withKnownNat sn (k (TableType sn ty))
  RationalT  -> k RationalType
  TupleT ts -> withTypes ts $ \tys -> k (TupleType tys)
  -- (a point of ℙ¹ or Ĉ is held as its homogeneous coordinates: see
  -- 'ProjectiveT')
  ProjectiveT -> k (Pair2Type ComplexType ComplexType)
  ExtComplexT -> k (Pair2Type ComplexType ComplexType)

-- | Forget the type-level index of a 'TypeProxy'; inverse of 'withType'.
typeToFS :: TypeProxy t -> FSType
typeToFS = \case
  VoidType     -> VoidT
  BooleanType  -> BooleanT
  IntegerType  -> IntegerT
  RealType     -> RealT
  ComplexType  -> ComplexT
  ColorType    -> ColorT
  ImageType    -> ImageT
  TextType     -> TextT
  RationalType -> RationalT
  ListType t   -> ListT (typeToFS t)
  TableType n t -> TableT (TN.fromSNat n) (typeToFS t)
  TupleType ts -> TupleT (typeProxiesToList ts)

pattern Boolean_ :: forall (t :: FSType). () => (t ~ 'BooleanT) => HaskellType t -> Scalar t
pattern Boolean_ x = Scalar BooleanType x

pattern Integer_ :: forall (t :: FSType). () => (t ~ 'IntegerT) => HaskellType t -> Scalar t
pattern Integer_ x = Scalar IntegerType x

pattern Real_ :: forall (t :: FSType). () => (t ~ 'RealT) => HaskellType t -> Scalar t
pattern Real_ x    = Scalar RealType x

pattern Complex_ :: forall (t :: FSType). () => (t ~ 'ComplexT) => HaskellType t -> Scalar t
pattern Complex_  pair = Scalar ComplexType pair

pattern Rational_ :: forall (t :: FSType). () => (t ~ 'RationalT) => HaskellType t -> Scalar t
pattern Rational_ pair = Scalar RationalType pair

pattern Color_ :: forall (t :: FSType). () => (t ~ 'ColorT) => HaskellType t -> Scalar t
pattern Color_ c = Scalar ColorType c

showType :: TypeProxy t -> String
showType = \case
  BooleanType  -> "truth value"
  IntegerType  -> "integer"
  RealType     -> "real number"
  ComplexType  -> "complex number"
  RationalType -> "rational number"
  ColorType    -> "color"
  VoidType     -> "unit"
  ImageType    -> "image"
  TextType     -> "text"
  TupleType ts -> "(" <> intercalate " x " (partsOf showType ts) <> ")"
  ListType x   -> "list of " <> showType x
  TableType n x -> show (TN.fromSNat n) <> "-dimensional table of " <> showType x

ppType :: TypeProxy t -> String
ppType = \case
  BooleanType  -> "Boolean"
  IntegerType  -> "ℤ"
  RealType     -> "ℝ"
  ComplexType  -> "ℂ"
  RationalType -> "Rational"
  ColorType    -> "Color"
  VoidType     -> "Unit"
  ImageType    -> "Image"
  TextType     -> "Text"
  TupleType ts -> "(" ++ intercalate " × " (partsOf ppType ts) ++ ")"
  ListType t   -> "List of " ++ ppType t
  TableType n t -> "Table " ++ show (TN.fromSNat n) ++ " of " ++ ppType t

showValue :: TypeProxy t -> HaskellType t -> String
showValue ty v = case ty of
  BooleanType  -> if v then "true" else "false"
  IntegerType  -> show v
  RealType     -> show v
  ComplexType  -> let x :+ y = v
                   in show x <> " + " <> show y <> "i"
  RationalType -> let (x, y) = v
                   in show x <> " / " <> show y
  ColorType    -> show (colorToRGB v)
  VoidType     -> "n/a"
  ImageType    -> "(image)"
  TextType     -> v
  TupleType ts -> intercalate " , " (valueParts showValue ts v)
  ListType xt -> "[" ++ intercalate ", " (map (showValue xt) v) ++ "]"
  TableType{} -> show v

-- | Something about each of a tuple's parts' types.
partsOf :: (forall t. TypeProxy t -> r) -> TypeProxies ts -> [r]
partsOf f = \case
  TNil -> []
  TCons t rest -> f t : partsOf f rest

-- | Something about each of a tuple's parts.
valueParts :: (forall t. TypeProxy t -> HaskellType t -> r) -> TypeProxies ts -> HTuple ts -> [r]
valueParts f ts v = case ts of
  TNil -> []
  TCons t rest -> case v of HCons x xs -> f t x : valueParts f rest xs

instance An SomeType where
  an = an . show

instance KnownType t => An (TypeProxy t) where
  an = an . SomeType

-- | Show a value the way a user would type it into a text box (see
-- 'Language.Value.Parser.parseInputValue', which reads it back). Text is
-- shown as it is, except inside a list, where each item is quoted.
toUserString :: TypeProxy t -> HaskellType t -> String
toUserString ty0 = case ty0 of
  TextType -> id
  _        -> tidy . go ty0
  where
    tidy :: String -> String
    tidy s = case ty0 of
      ListType _ -> reverse . drop 1 . reverse . drop 1 $ s
      _ -> s

    go :: TypeProxy ty -> HaskellType ty -> String
    go ty v = case ty of
      RealType -> printf "%0.14f" v
      ComplexType -> let x :+ y = v
                     in if y == 0 then go RealType x
                        else if x == 0 then go RealType y ++ "𝑖"
                             else if y <0 then printf "%0.14f - %0.14f𝑖" x (-y)
                                  else printf "%0.14f + %0.14f𝑖" x y
      ColorType -> let (r,g,b) = colorToRGB v
                   in printf "rgb(%0.3f, %0.3f, %0.3f)"
                      (fromIntegral r / 255.0 :: Double)
                      (fromIntegral g / 255.0 :: Double)
                      (fromIntegral b / 255.0 :: Double)
      TupleType ts -> "(" ++ intercalate ", " (valueParts go ts v) ++ ")"
      ListType ity -> "[" ++ intercalate ", " (map (go ity) v) ++ "]"
      TextType -> quoteText v
      _ -> showValue ty v

-- | Quote text as a literal, escaping quotes, backslashes, line breaks, and
-- tabs as the tokenizer expects.
quoteText :: String -> String
quoteText str = "\"" ++ concatMap escape str ++ "\""
  where
    escape = \case
      '"'  -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      c    -> [c]


-- | How an autocolor lookup treats a point (see "Actor.Autocolor").
data AutocolorMode
  = AddPoint
    -- ^ @autocolor@: the nearest entry's color, adding the point (with a
    -- new color) if no entry is near enough
  | NearestPoint
    -- ^ @nearest_autocolor@: the nearest entry's color, or else the
    -- group's miss color
  | BlendPoints
    -- ^ @get_autocolor@: the nearest entry's color, or else a blend of
    -- every entry's color, weighted by nearness
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The function a script calls for each mode.
autocolorModeName :: AutocolorMode -> String
autocolorModeName = \case
  AddPoint -> "autocolor"
  NearestPoint -> "nearest_autocolor"
  BlendPoints -> "get_autocolor"

-- | How compiled code passes the mode to the host (see @autocolor_cache.c@).
autocolorModeCode :: AutocolorMode -> Integer
autocolorModeCode = \case
  NearestPoint -> 0
  AddPoint -> 1
  BlendPoints -> 2
