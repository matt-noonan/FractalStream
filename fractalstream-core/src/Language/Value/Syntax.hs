{-# language UndecidableInstances #-}
-- | The surface (untyped) syntax of value expressions, as produced by the
-- parser. Unlike 'Language.Value.Value', nothing here is indexed by type or
-- environment: an 'Expr' is just a tree annotated with source ranges.
-- Typing ("Language.Value.Typing") decorates the same tree with an 'FSType'
-- on every node, and elaboration ("Language.Value.Elaborate") turns that
-- decorated tree into a typed 'Language.Value.Value'.
module Language.Value.Syntax
  ( Syn(..)
  , synRange
  , ExprF(..)
  , BinOp(..)
  , UnOp(..)
  , Color3Op(..)
  , Expr
  , TExpr
  , mkExpr
  , exprType
  , stripTypes
  , exprNames
  , textLiteral
  , integerLiteral
  , spreadName
  , isSpreadName
  ) where

import qualified Data.Set as Set
import Data.Set (Set)
import Data.List (isPrefixOf)


import Language.Type
import Language.Parser.SourceRange

-- | A tree of @f@-shaped nodes, each carrying an annotation @a@.
data Syn f a = Syn { synAnn :: a, synNode :: f (Syn f a) }

deriving instance (Show a, Show (f (Syn f a))) => Show (Syn f a)

instance Functor f => Functor (Syn f) where
  fmap g (Syn a n) = Syn (g a) (fmap (fmap g) n)

class HasRange a where range :: a -> SourceRange
instance HasRange SourceRange where range = id
instance HasRange (SourceRange, t) where range = fst

synRange :: HasRange a => Syn f a -> SourceRange
synRange = range . synAnn

data BinOp
  = OpAdd | OpSub | OpMul | OpDiv | OpIDiv | OpPow | OpMod
  | OpOr | OpAnd
  | OpExactEq     -- ^ @≡@
  | OpApproxEq    -- ^ @=@
  | OpApproxNEq   -- ^ @≠@
  | OpLt | OpGt | OpLe | OpGe
  deriving (Eq, Show)

data UnOp
  = OpNeg | OpNot | OpAbs
  | OpEscapes | OpVanishes
  | OpStops
    -- ^ @x stops@: only meaningful in a loop's condition, where
    -- "Language.Code.Stops" rewrites it away before typing
  | OpInvert
  | OpPrevious
    -- ^ @previous x@ is only meaningful within a loop
  deriving (Eq, Show)

data Color3Op = OpBlend | OpRGB | OpHSV | OpHSL
  deriving (Eq, Show)

data ExprF r
  = ELit String SomeHaskellType
    -- ^ A constant, with a description used in error messages
  | EVar String
  | ECast r FSType
  | EITE r r r
  | EPair r r
  | EList [r]
  | EBin BinOp r r
  | EUn UnOp r
  | EApp String r
    -- ^ A named unary builtin function (@sin@, @re@, @round@, @rainbow@, ...)
  | EColor3 Color3Op r r r
  | EAutocolor AutocolorMode r r
    -- ^ @autocolor(n, p)@, @nearest_autocolor(n, p)@, or
    -- @get_autocolor(n, p)@ (by mode); see "Actor.Autocolor".
    -- The group number @n@ has to be an integer literal, which typing
    -- checks (see 'integerLiteral')
  | EDiff r r
    -- ^ @diff(e, x)@: the derivative of @e@ with respect to @x@, following
    -- the variables @e@ uses back to @x@ (see "Language.Code.Derivatives")
  | EPartial r r
    -- ^ @partial(e, x)@: the derivative of @e@ with respect to @x@, with
    -- every other variable a constant
  | EText [r]
  | EJoin [r]
  | EAppend r r
  | EPrepend r r
  | ERemove r String r
  | EFind r String r r
  | ETransform r String r
  | ERange r r
  | ELength r
  | EIndex Bool r r
  | ETableIndex r [r]
  | ETablePoint r r [r]
    -- ^ @T \@ point z@, or @T \@ (point z, m, ...)@: the cell nearest a
    -- point, in the first two dimensions, at the other indices (made from
    -- an 'EIndex' by type checking).
  | ETableSlice r (Maybe r) [Maybe r]
    -- ^ @T \@ (j, *)@, or @T \@ (point z, *)@: the list of a table's
    -- elements along its one @*@ dimension (each 'Nothing'), at the
    -- other indices, and at a point if there is one (made from an 'EIndex'
    -- by type checking).
  | EPointIndex r
    -- ^ @point z@, standing for the first two indices of a table.
  | ESliceAll
    -- ^ @*@, standing for every index along one dimension of a table.
  | ETableSize r
    -- ^ @table_size(T)@: an integer, or a tuple of one per dimension.
  | ETablePointOr r r r
    -- ^ @T \@ point z else v@, or @T \@ (point z, m) else v@ (the table,
    -- its index, and @v@): the cell's value, or @v@ for a point off the
    -- table. Type checking makes it @if z in T then T \@ ... else v@.
  | ETableHas r r
    -- ^ @z in T@: whether a point is on a 2-dimensional table (the
    -- table, then the point).
  | ETableCell r r
    -- ^ @table_cell(T, z)@: the indices of the cell a point is in, as a
    -- pair (on the table or not).
  | ETableCellPoint r [r]
    -- ^ @table_point(T, (j, k))@: the point at the center of a cell (its
    -- indices: one tuple, split into integers by type checking).
    -- ^ A table, indexed by one integer per dimension (made from an
    -- 'EIndex' by type checking).
  | ELet String r r
    -- ^ A local binding, scoped over the second expression
  | ECall String [r]
    -- ^ A call to a user-defined function; these are expanded into 'ELet's
    -- (see "Language.Code.Typecheck") before typing
  | EDerivCall String Int [r]
    -- ^ @f'(x)@, @f''(x)@, ...: a derivative of a user-defined function of
    -- one variable, by the number of primes; expanded into a 'EDiff' (see
    -- "Language.Code.Typecheck.Functions") before typing
  | EWiden FSType r
    -- ^ The value, converted to at least the given type
  | EProj Bool r
    -- ^ The first (@False@) or second (@True@) part of a pair. No script
    -- can write one: tuple assignments and tuple norms use them (see
    -- "Language.Code.Tuples").
  | ETupleProj Int r
    -- ^ @proj2(t)@: the k-th part of a tuple, counting the parts of
    -- @(a, b, c)@ (which is @(a, (b, c))@) as a, b, c. Typing makes it
    -- 'EProj's, once it knows how many parts the tuple has.
  | EAdvice String
    -- ^ A parse that is accepted only to produce a helpful error
  | EFunRef String
    -- ^ A function, by its name, given as an argument to a function or
    -- a code block (see "Language.Code.FunctionArgs")
  | ELambda [String] r
    -- ^ @w -> e@ (or @(u, v) -> e@): a function written where it's given,
    -- as an argument to a function or a code block
  | ECompose r r
    -- ^ @f ∘ g@: a function, given or applied like a function written in
    -- place; made one (@w -> f(g(w))@) when calls are expanded (see
    -- "Language.Code.Typecheck.Functions")
  | EDerivOf r Int r
    -- ^ @(f ∘ g)'(x)@: a derivative of a function that isn't named, by
    -- the number of primes, at the argument
  | EInfinity
    -- ^ @∞@ (or @infinity@): the point at infinity of Ĉ
  | EHomogeneous [r]
    -- ^ @[a : b]@: a point of ℙ¹, by its homogeneous coordinates (and,
    -- with more of them, reserved for ℙⁿ)
  | EChart r
    -- ^ @chart(p)@: a point of ℙ¹ or Ĉ in the chart where it's nearest
    -- the origin, @(w, k)@, with @|w| <= 1@ and @k@ the chart's index:
    -- @(affine(k, p), k)@
  | EAffine r r
    -- ^ @affine(k, p)@: a point of ℙ¹ or Ĉ in the @k@th affine chart,
    -- divided by its @k@th homogeneous coordinate: @affine(1, [a : b])@
    -- is @a / b@, and @affine(0, [a : b])@ is @b / a@
  | EChordal r r
    -- ^ @chordal(p, q)@: the distance between two points of the Riemann
    -- sphere (the unit sphere), in a straight line
  | EZero
    -- ^ A placeholder of whatever type is expected of it (a variable's
    -- declared or inferred type), as zero, @false@, @black@, @""@, or
    -- @[]@: what the result of a @function@ starts out as before its body
    -- gives it a value (see "Language.Code.FunctionBlocks"). No script can
    -- write one.
  | EZeroLike r
    -- ^ Zero, in the shape of the value given: what a derivative is
    -- where the value doesn't depend on the variable (see
    -- "Language.Value.Differentiate", which works before types are
    -- known). The value is only typed, never computed: a number's zero
    -- is the integer 0, and a tuple's has a 0 for each number in it. No
    -- script can write one.
  deriving (Show, Functor, Foldable, Traversable)

-- | Values straight out of the parser.
type Expr = Syn ExprF SourceRange

-- | Values after typing: every node knows its own type.
type TExpr = Syn ExprF (SourceRange, FSType)

mkExpr :: SourceRange -> ExprF Expr -> Expr
mkExpr = Syn

exprType :: TExpr -> FSType
exprType = snd . synAnn

stripTypes :: TExpr -> Expr
stripTypes = fmap fst

-- | Every variable and function name mentioned in an expression (an
-- over-approximation of what it depends on: binders are ignored).
exprNames :: Syn ExprF a -> Set String
exprNames (Syn _ node) = here <> foldMap exprNames node
  where
    here = case node of
      EVar n -> Set.singleton n
      ECall f _ -> Set.singleton f
      EFunRef f -> Set.singleton f
      EDerivCall f _ _ -> Set.singleton f
      _ -> Set.empty

-- | The name of a variable holding a tuple that is spread over a
-- function's parameters (see 'Language.Code.Typecheck.Functions.splitArgs'),
-- made from a name unique to the call.
spreadName :: String -> String
spreadName = ("[internal] spread " ++)

isSpreadName :: String -> Bool
isSpreadName = ("[internal] spread " `isPrefixOf`)

-- | The value of an expression that's just an integer literal.
integerLiteral :: Syn ExprF a -> Maybe Integer
integerLiteral (Syn _ (ELit _ (SomeHaskellType IntegerType n))) = Just (fromIntegral n)
integerLiteral _ = Nothing

-- | The text of an expression that's just a text literal (@"like this"@).
textLiteral :: Syn ExprF a -> Maybe String
textLiteral (Syn _ (ELit _ (SomeHaskellType TextType s))) = Just s
textLiteral _ = Nothing
