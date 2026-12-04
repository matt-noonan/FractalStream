-- | The surface (untyped) syntax of code, as produced by the parser.
-- Blocks are flat lists of statements: the scope of a variable declaration
-- (or function definition) is the rest of its block, which is worked out
-- during elaboration ("Language.Code.Typecheck") rather than by the
-- grammar.
module Language.Code.Syntax
  ( Stmt(..)
  , StmtF(..)
  , DrawStmt(..)
  , LoopKind(..)
  , Pattern(..)
  , Param(..)
  , paramNames
  , parameterCopyName
  , parameterCopyOf
  , patternNames
  , patternRange
  , stmtNames
  , definedNames
  ) where

import qualified Data.Set as Set
import Data.Set (Set)
import Data.List (stripPrefix)

import Language.Type
import Language.Parser.SourceRange
import Language.Value.Syntax
import Language.Draw (RadiusUnit(..))

data Stmt = Stmt { stmtRange :: SourceRange, stmtNode :: StmtF }
  deriving Show

-- | What a tuple assignment assigns to: a variable, or a tuple of
-- patterns: @(a, b, c)@ takes a tuple of three apart, and @(a, (b, c))@
-- one of two whose second part is a tuple of two.
-- | A function's or @define@'s parameter: a variable of its own, holding
-- a copy of the argument, or (written @&x@) the caller's variable itself,
-- by another name (see "Language.Code.Procedures" and
-- "Language.Code.ByName"). A function can't change one.
data Param = Param { paramName :: String, paramByName :: Bool }
  deriving (Eq, Show)

paramNames :: [Param] -> [String]
paramNames = map paramName

-- | The name of the variable holding a value parameter's copy of its
-- argument, for one call or run (the k-th) of a function with a body or a
-- code block: @[internal] f.p #k (parameter)@. (Its own variables are
-- @[internal] f.v #k@.)
parameterCopyName :: String -> String -> Int -> String
parameterCopyName f p k = "[internal] " ++ f ++ "." ++ p ++ " #" ++ show k ++ parameterMark

-- | The function or code block, and the parameter, a parameter's copy is
-- of (see 'parameterCopyName').
parameterCopyOf :: String -> Maybe (String, String)
parameterCopyOf n = do
  rest <- stripPrefix "[internal] " n
  fpk <- reverse <$> stripPrefix (reverse parameterMark) (reverse rest)
  -- (`f.p #k`, read from the end, as f can have a space in it: `[std] f`)
  case break (== '.') (drop 1 (dropWhile (/= ' ') (reverse fpk))) of
    (rp, _ : rf) | not (null rp) -> Just (reverse rf, reverse rp)
    _ -> Nothing

parameterMark :: String
parameterMark = " (parameter)"

data Pattern
  = PVar SourceRange String
  | PTuple SourceRange [Pattern]
    -- ^ @(a, b, c)@: a tuple's parts, two or more
  deriving Show

-- | The variables a pattern names, from left to right.
patternNames :: Pattern -> [String]
patternNames = \case
  PVar _ n -> [n]
  PTuple _ ps -> concatMap patternNames ps

patternRange :: Pattern -> SourceRange
patternRange = \case
  PVar sr _ -> sr
  PTuple sr _ -> sr

data LoopKind
  = LoopWhile     -- ^ @while c: body@
  | LoopUntil     -- ^ @until c: body@
  | LoopDoWhile   -- ^ @repeat: body while c@
  | LoopDoUntil   -- ^ @repeat: body until c@
  deriving (Eq, Show)

data StmtF
  = SBlock [Stmt]
    -- ^ A block of statements, with its own scope
  | SDecl String (Maybe FSType) Expr
    -- ^ @x : T := e@, or @x := e@ (with the type taken from @e@)
  | SSet String Expr
  | SDeclTuple Pattern Expr
    -- ^ @x, y := e@ (or @(x, y) := e@): declare each variable, with the
    -- matching part of @e@'s value (see "Language.Code.Tuples")
  | SDeclHomogeneous [String] Expr
    -- ^ @[a : b] := p@: declare @a@ and @b@ as homogeneous coordinates of
    -- the point @p@ of ℙ¹ or Ĉ (see "Language.Code.Projective")
  | SSetTuple Pattern Expr
    -- ^ @x, y <- e@ (or @(x, y) <- e@): set each variable at once to the
    -- matching part of @e@'s value
  | SFun String [Param] Expr
    -- ^ @f(x, y) := e@
  | SFunction String [Param] Stmt
    -- ^ @function f(x, y):@ followed by a block, which gives @f@ its value
    -- (see "Language.Code.FunctionBlocks")
  | SIf Expr Stmt Stmt
  | SLoop LoopKind Expr (Maybe Expr) Stmt
    -- ^ loop kind, condition, optional iteration limit, body
  | SIterate Pattern Expr Bool Expr (Maybe Expr)
    -- ^ @iterate x -> e while/until c up to n times@, or with a tuple:
    -- @iterate (x, y) -> (e1, e2) ...@, or
    -- @iterate x -> e for n times@
  | SPass
  | SDraw DrawStmt
  | SSetTable String Expr Expr
    -- ^ @T \@ (j, k) <- v@, or @T \@ point z <- v@, or a slice: @T \@ (j, *)
    -- <- xs@ (the index can have 'EPointIndex' and 'ESliceAll' parts)
  | SResize String Expr (Maybe Expr)
    -- ^ @resize T to (w, h)@, maybe @filled with v@
  | SAllocate String Expr (Maybe (Expr, Expr)) (Maybe Expr)
    -- ^ @reset T to (w, h)@, maybe @from p to q@, maybe
    -- @filled with v@
  | SForEach String String Stmt
    -- ^ @for each item in list: body@
  | SWithFirst String Expr String Stmt (Maybe Stmt)
    -- ^ @with first item matching p in list: body else: fallback@
  | SProc String [Param] Stmt
    -- ^ @define name(x, &y):@ followed by a block of code
  | SRun String (Maybe Expr)
    -- ^ @run name@, or @run name(a, b)@ (with the arguments parsed as one
    -- expression, a tuple when there are several, like a function call)
  deriving Show

data DrawStmt
  = DrawPointAt Expr
  | DrawCircleAt Bool Expr Expr RadiusUnit
    -- ^ filled or not, the center, the radius, and what it's measured in
  | DrawRectFrom Bool Expr Expr
  | DrawLineFrom Expr Expr
  | UseStroke Expr
  | UseFill Expr
  | EraseAll
  | WriteAt Expr Expr
  deriving Show

-- | Every variable and function name mentioned in a statement (an
-- over-approximation of what it depends on: scoping is ignored).
stmtNames :: Stmt -> Set String
stmtNames (Stmt _ node) = case node of
  SBlock body -> foldMap stmtNames body
  SDecl n _ e -> Set.insert n (exprNames e)
  SSet n e -> Set.insert n (exprNames e)
  SDeclTuple p e -> Set.fromList (patternNames p) <> exprNames e
  SSetTuple p e -> Set.fromList (patternNames p) <> exprNames e
  SDeclHomogeneous ns e -> Set.fromList ns <> exprNames e
  SFun f _ e -> Set.insert f (exprNames e)
  SFunction f _ body -> Set.insert f (stmtNames body)
  SIf c yes no -> exprNames c <> stmtNames yes <> stmtNames no
  SLoop _ c lim body -> exprNames c <> foldMap exprNames lim <> stmtNames body
  SIterate p e _ c lim -> Set.fromList (patternNames p) <> exprNames e <> exprNames c <> foldMap exprNames lim
  SPass -> Set.empty
  SSetTable n ix v -> Set.insert n (exprNames ix <> exprNames v)
  SResize n sz fill -> Set.insert n (exprNames sz <> foldMap exprNames fill)
  SAllocate n sz corners fill -> Set.insert n (exprNames sz <> foldMap (\(p, q) -> exprNames p <> exprNames q) corners
                                             <> foldMap exprNames fill)
  SDraw d -> case d of
    DrawPointAt p -> exprNames p
    DrawCircleAt _ c r _ -> exprNames c <> exprNames r
    DrawRectFrom _ a b -> exprNames a <> exprNames b
    DrawLineFrom a b -> exprNames a <> exprNames b
    UseStroke c -> exprNames c
    UseFill c -> exprNames c
    EraseAll -> Set.empty
    WriteAt t p -> exprNames t <> exprNames p
  SForEach item list body -> Set.fromList [item, list] <> stmtNames body
  SWithFirst item p list body fallback ->
    Set.fromList [item, list] <> exprNames p <> stmtNames body <> foldMap stmtNames fallback
  SProc name _ body -> Set.insert name (stmtNames body)
  SRun name arg -> Set.insert name (foldMap exprNames arg)

-- | The names a declaration or function definition defines.
definedNames :: Stmt -> [String]
definedNames (Stmt _ node) = case node of
  SDecl n _ _ -> [n]
  SDeclTuple p _ -> patternNames p
  SDeclHomogeneous ns _ -> ns
  SFun f _ _ -> [f]
  SFunction f _ _ -> [f]
  SProc name _ _ -> [name]
  _ -> []
