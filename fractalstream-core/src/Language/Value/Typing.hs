-- | The typing pass for value expressions: decorates every node of a
-- surface 'Expr' with its own 'FSType', given the types of the variables
-- in scope.
--
-- This is bidirectional. 'synth' computes the smallest type a node can
-- have (e.g. @1 + 2@ is an integer, @x / 2@ is at least real); 'check'
-- accepts any synthesized type that can be implicitly converted to the
-- expected one (integer → real → complex, and numbers → text), and
-- otherwise pushes the expected type down into the structural nodes
-- (pairs, lists, if/then/else, list operations) that can adopt it. No
-- typed AST is built here, and there is no backtracking beyond that one
-- fallback; "Language.Value.Elaborate" then builds the typed AST from the
-- decorated tree, inserting the conversions at node boundaries.
--
-- The rules mirror the older closure-based typechecker (which these
-- replaced), so that elaboration produces the same typed ASTs it did, down
-- to the placement of conversions -- except for comparisons, which now use
-- integer comparison for integers, and `escapes`/`vanishes`/@=@, which now
-- take real absolute values of real numbers rather than first converting
-- them to complex numbers.
module Language.Value.Typing
  ( TypeEnv(..)
  , typeEnvOf
  , strictTypeEnv
  , lenientTypeEnv
  , structuralJoin
  , synth
  , tupleParts
  , tableIndexParts
  , check
  , asPlanePoint
  , coercible
  , joinType
  , anType
  , isProjective
  , surfaceTypeMarker
  , surfaceTypeEnvOf
  , markSphere
  ) where

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (isInfixOf, stripPrefix, findIndex, tails)
import Data.Char (isAlphaNum)
import Text.Read (readMaybe)

import Language.Type
import Language.Environment
import Language.Typecheck
import Language.Parser.SourceRange
import Language.Value.Syntax
import Language.Value.Builtins
import Language.Parser (isOwnableBuiltin)
import Language.Value.Differentiate
import Language.Value.Arithmetic (euclidDiv)
import Data.Color (black)

-- | The types of the variables in scope.
data TypeEnv = TypeEnv
  { tyVars :: Map String FSType
  , tyLenient :: Bool
    -- ^ In lenient mode, used during type inference, a list-valued
    -- subexpression that would need to be widened to a larger item type is
    -- just assumed to have that type, and branches are joined structurally.
    -- These are what the inferred variables involved will need to be raised
    -- to; elaboration checks the final result in the usual, strict mode.
  }

typeEnvOf :: EnvironmentProxy env -> TypeEnv
typeEnvOf = strictTypeEnv . Map.map (\(SomeType t) -> typeToFS t) . envToMap

-- | The types of an environment's variables as a script sees them, before
-- points of the sphere are made into pairs ("Language.Code.Projective"):
-- 'typeEnvOf', but with a variable marked as a point of Ĉ or ℙ¹ having
-- that type. (Elaboration, after, sees the pairs: 'typeEnvOf'.)
surfaceTypeEnvOf :: EnvironmentProxy env -> TypeEnv
surfaceTypeEnvOf env = (typeEnvOf env) { tyVars = markSphere (tyVars (typeEnvOf env)) }

-- | Each variable with a marker beside it (see 'surfaceTypeMarker'), at
-- the type the marker says.
markSphere :: Map String FSType -> Map String FSType
markSphere vs = Map.union marked vs
  where
    marked = Map.fromList
      [ (n, t) | k <- Map.keys vs, Just rest <- [stripPrefix markerPrefix k]
               , let (n, t0) = breakOn markerSeparator rest
               , Just t <- [readMaybe t0], Map.member n vs ]
    breakOn sep str = case findIndex (sep `isPrefixOf`) (tails str) of
      Just ix -> (take ix str, drop (ix + length sep) str)
      Nothing -> (str, "")

-- | The name of a marker in an environment (a truth value, which no
-- script can name) saying the type a variable beside it has for a script,
-- when that has points of the sphere in it, Ĉ or ℙ¹ (see
-- "Language.Code.Projective"): the environment holds it with each point a
-- pair of complex numbers. A field of @List of Ĉ@, say, or a sphere
-- viewer's tool's point.
surfaceTypeMarker :: String -> FSType -> String
surfaceTypeMarker n t = markerPrefix ++ n ++ markerSeparator ++ show t

markerPrefix, markerSeparator :: String
markerPrefix = "[internal] surface type of "
markerSeparator = " is "

strictTypeEnv, lenientTypeEnv :: Map String FSType -> TypeEnv
strictTypeEnv vs = TypeEnv vs False
lenientTypeEnv vs = TypeEnv vs True

anType :: FSType -> String
anType = an . typeName

-- | How a type is named in messages (as 'showType' names a 'TypeProxy').
typeName :: FSType -> String
typeName = \case
  ProjectiveT -> "point of ℙ¹"
  ExtComplexT -> "point of Ĉ (an extended complex number)"
  ListT t -> "list of " <> typeName t
  Pair a b -> "(" <> typeName a <> " x " <> typeName b <> ")"
  TableT n t -> show n <> "-dimensional table of " <> typeName t
  t -> withType t showType

-- | A point of ℙ¹ or Ĉ (see 'ProjectiveT'), which only typing knows.
isProjective :: FSType -> Bool
isProjective t = t == ProjectiveT || t == ExtComplexT

-- | What to say when a point of ℙ¹ or Ĉ is used where a number has to
-- be.
onTheSphere :: TExpr -> TC a
onTheSphere t = advise (synRange t)
  (subject ++ " a point of the Riemann sphere, which isn't a number: there, only arithmetic \
   \(in Ĉ), `=`, `chordal`, `escapes` and `vanishes` are defined. For the complex number \
   \it is in the plane, use `affine(1, " ++ arg ++ ")`.")
  where (subject, arg) = case synNode t of
          EVar n -> ("`" ++ n ++ "` is", n)
          _ -> ("This is", "...")

------------------------------------------------------
-- Implicit conversions
------------------------------------------------------

numericRank :: FSType -> Maybe Int
numericRank = \case
  IntegerT -> Just 0
  RealT    -> Just 1
  ComplexT -> Just 2
  _        -> Nothing

isNumeric :: FSType -> Bool
isNumeric = isJust . numericRank

-- | Can a value of the first type be implicitly converted to the second?
coercible :: FSType -> FSType -> Bool
coercible from to
  | from == to = True
  | Just i <- numericRank from, Just j <- numericRank to = i <= j
  -- (a number is a point of Ĉ: `z` is `[z : 1]`)
  | to == ExtComplexT = isNumeric from
  | to == TextT = isNumeric from
  | otherwise = False

-- | The smallest type both arguments can be converted to, if there is one.
-- Only the numeric tower is joined; text conversions are only ever used
-- when checking against an expected text type.
joinType :: FSType -> FSType -> Maybe FSType
joinType a b
  | a == b = Just a
  | Just i <- numericRank a, Just j <- numericRank b = Just (if i >= j then a else b)
  | a == ExtComplexT, isNumeric b = Just a
  | b == ExtComplexT, isNumeric a = Just b
  | otherwise = Nothing

------------------------------------------------------
-- Checking
------------------------------------------------------

check :: TypeEnv -> FSType -> Expr -> TC TExpr
check env ty e = case pushdown env ty e of
  -- An expected text type is pushed down first, so that e.g.
  -- @if c then 1 else "x"@ converts each branch to text.
  Just pushed | ty == TextT -> pushed `catchError` \err -> synthOr (throwError err)
  Just pushed -> synthOr pushed
  Nothing -> do
    t <- synth env e
    if coercible (exprType t) ty then pure t
    else if isProjective (exprType t) && isNumeric ty then onTheSphere t
    -- (a tuple whose parts each convert: part by part)
    else if isPairT ty && tupleJoin (exprType t) ty == Just ty then widenTuple env (synRange t) ty t
    else throwError (mismatch t ty)
  where
    -- Use the synthesized type if it converts to the expected one,
    -- otherwise fall back to the given alternative.
    synthOr fallback = do
      r <- (Right <$> synth env e) `catchError` (pure . Left)
      case r of
        Right t | coercible (exprType t) ty -> pure t
        _ -> fallback

-- | A point of the plane, for a table's place in it: a complex number, or
-- a pair of real numbers @(x, y)@ (as a real viewer's points are), which
-- is the complex number @x + y i@.
asPlanePoint :: TypeEnv -> Expr -> TC Expr
asPlanePoint env p@(Syn sr _) = synth env p <&> \t -> case exprType t of
  Pair a b | realish a && realish b ->
    let n = "[internal] plane point " ++ show sr
        v = Syn sr (EVar n)
        part isSecond = Syn sr (EProj isSecond v)
        im = Syn sr (ELit "i" (SomeHaskellType ComplexType (0 :+ 1)))
    in Syn sr (ELet n p (Syn sr (EBin OpAdd (part False) (Syn sr (EBin OpMul (part True) im)))))
  _ -> p
  where realish t = t `elem` [IntegerT, RealT]

checkPlanePoint :: TypeEnv -> Expr -> TC TExpr
checkPlanePoint env p = asPlanePoint env p >>= check env ComplexT

mismatch :: TExpr -> FSType -> TCError
mismatch t ty =
  Surprise (synRange t) (describe (synNode t)) (anType (exprType t)) (Expected (anType ty))

-- | The derivative of @f@ with respect to the variable @x@, every other
-- variable a constant.
synthDerivative :: TypeEnv -> SourceRange -> Expr -> Expr -> TC TExpr
synthDerivative env sr x f = do
  x' <- synth env x
  f' <- synth env f
  case synNode x of
    -- `f'(w)` at a point `w` of Ĉ: the rational function f' at `w` (a
    -- value, which doesn't depend on a chart, as a derivative of the map
    -- at ∞ would)
    EVar n | exprType x' == ExtComplexT, isDerivativeCallVar n
           , isProjective (exprType f') || isNumeric (exprType f') -> do
      df <- differentiateWith (DiffEnv n False Map.empty Set.empty Map.empty) f
      synth env (Syn sr (EWiden ExtComplexT df))
    _ -> synthNumericDerivative env sr x f x' f'

-- | Whether a variable is the one a derivative call @f'(a)@ is expanded
-- around (see 'Language.Code.Typecheck.Functions.expandCalls', which
-- names it @[internal] f'.x #k@).
isDerivativeCallVar :: String -> Bool
isDerivativeCallVar n = "[internal] " `isPrefixOf` n && "'." `isInfixOf` n

synthNumericDerivative :: TypeEnv -> SourceRange -> Expr -> Expr -> TExpr -> TExpr -> TC TExpr
synthNumericDerivative env sr x f x' f' = do
  when (any (isProjective . exprType) [x', f']) $
    advise sr "A derivative on the Riemann sphere depends on the chart it's taken in, so it \
              \isn't there yet: take it of `affine(1, p)`, or of the complex numbers the point is \
              \made from."
  -- (a tuple of numbers is differentiated part by part)
  let tupleValued = isPairT (exprType f') && isJust (numericParts sr (exprType f') (Syn sr (EVar "")))
  case filter (not . isNumeric . exprType) ([x'] ++ [f' | not tupleValued]) of
    bad : _ -> throwError (mismatch bad RealT)
    [] -> pure ()
  var <- case synNode x of
    EVar n | exprType x' `elem` [RealT, ComplexT] -> pure n
    _ -> throwError (DiffInputMustBeVariable (synRange x))
  df <- differentiateWith (DiffEnv var (exprType x' == RealT) Map.empty Set.empty Map.empty) f
  -- The derivative is at least real, and at least as big as the types of
  -- the variable and the function (each part's, for a tuple: see 'EWiden').
  let t = fromMaybe ComplexT (joinType RealT =<< joinType (exprType x')
                                                 (if tupleValued then RealT else exprType f'))
  synth env (Syn sr (EWiden t df))

-- | Push an expected type into a node that can adopt it, for the nodes
-- where that can succeed even though synthesis did not produce a type
-- convertible to the expected one.
pushdown :: TypeEnv -> FSType -> Expr -> Maybe (TC TExpr)
pushdown env ty (Syn sr node) = fmap (fmap (Syn (sr, ty))) $ case (node, ty) of
  (EITE c yes no, _) -> Just $
    EITE <$> check env BooleanT c <*> check env ty yes <*> check env ty no
  (EPair x y, Pair t1 t2) -> Just $
    EPair <$> check env t1 x <*> check env t2 y
  (EList xs, ListT t) -> Just $
    EList <$> traverse (check env t) xs
  (EJoin xs, ListT _) -> Just $
    EJoin <$> traverse (check env ty) xs
  (EAppend lst x, ListT t) -> Just $
    EAppend <$> check env ty lst <*> check env t x
  (EPrepend lst x, ListT t) -> Just $
    EPrepend <$> check env ty lst <*> check env t x
  (ERemove lst n p, ListT t) -> Just $ do
    env' <- bind sr n t env
    ERemove <$> check env ty lst <*> pure n <*> check env' BooleanT p
  (EFind lst n p d, _) -> Just $ do
    env' <- bind sr n ty env
    EFind <$> check env (ListT ty) lst <*> pure n <*> check env' BooleanT p <*> check env ty d
  (ETransform lst n f, ListT t2) -> Just $ do
    lst' <- synth env lst
    t1 <- listItemType lst'
    env' <- bind sr n t1 env
    ETransform lst' n <$> check env' t2 f
  (ELet n v body, _) -> Just $ do
    v' <- synth env v
    env' <- bind sr n (exprType v') env
    ELet n v' <$> check env' ty body
  (EIndex _ (Syn _ (EVar n)) _, _)
    | Just TableT{} <- Map.lookup n (tyVars env) -> Nothing  -- (see synth)
  (EIndex cyc lst ix, _) -> Just $
    EIndex cyc <$> check env (ListT ty) lst <*> check env IntegerT ix
  (EZero, _) -> Just (synNode <$> (check env ty =<< zeroOf sr ty))
  _ -> Nothing

-- | The zero of a type, as an expression (see 'EZero').
zeroOf :: SourceRange -> FSType -> TC Expr
zeroOf sr = \case
  IntegerT -> lit IntegerType 0
  RealT -> lit RealType 0
  ComplexT -> lit ComplexType 0
  BooleanT -> lit BooleanType False
  ColorT -> lit ColorType black
  TextT -> lit TextType ""
  Pair t1 t2 -> (\a b -> Syn sr (EPair a b)) <$> zeroOf sr t1 <*> zeroOf sr t2
  ListT _ -> pure (Syn sr (EList []))
  ExtComplexT -> lit ComplexType 0
  ProjectiveT -> (\a b -> Syn sr (EHomogeneous [a, b])) <$> lit ComplexType 0 <*> lit ComplexType 1
  t -> advise sr ("A function can't give " ++ anType t ++ ".")
  where
    lit :: TypeProxy t -> HaskellType t -> TC Expr
    lit t v = pure (Syn sr (ELit "0" (SomeHaskellType t v)))

------------------------------------------------------
-- Synthesis
------------------------------------------------------

synth :: TypeEnv -> Expr -> TC TExpr
synth env (Syn sr node) = case node of

  ELit d c@(SomeHaskellType t _) -> done (typeToFS t) (ELit d c)

  EVar n -> case Map.lookup n (tyVars env) of
    Just t  -> done t (EVar n)
    Nothing -> throwError (MissingName sr n)

  -- (a point of ℙ¹ is one of Ĉ, and back, only by saying so)
  ECast x t | isProjective t -> do
    x' <- synth env x
    if isProjective (exprType x') || coercible (exprType x') t
      then done t (ECast x' t)
      else throwError (mismatch x' t)
  ECast x t -> do
    x' <- check env t x
    done t (ECast x' t)

  EITE c yes no -> do
    c' <- check env BooleanT c
    yes' <- synth env yes
    no' <- synth env no
    case joinIn env (exprType yes') (exprType no') of
      Just t  -> done t (EITE c' yes' no')
      -- (types that don't join as they are may still fit, as `(0, 0)`
      -- fits a pair of a complex number and an integer)
      Nothing ->
        (do no'' <- check env (exprType yes') no
            done (exprType yes') (EITE c' yes' no''))
        `catchError` \_ ->
        (do yes'' <- check env (exprType no') yes
            done (exprType no') (EITE c' yes'' no'))
        `catchError` \_ ->
        -- (tuples whose parts join, as `(1, 0)` and `(0, 1.0)` do: each
        -- branch at the tuple of the joined parts)
        (case tupleJoin (exprType yes') (exprType no') of
           Just t -> do
             yes'' <- check env t yes
             no'' <- check env t no
             done t (EITE c' yes'' no'')
           Nothing -> throwError (mismatch no' (exprType yes')))
        `catchError` \_ -> throwError (mismatch no' (exprType yes'))

  EPair x y -> do
    x' <- synth env x
    y' <- synth env y
    done (Pair (exprType x') (exprType y')) (EPair x' y')

  -- `proj2(t)`: the k-th part of the tuple, as the projections that get
  -- to it (the last part is the end of the chain of pairs)
  ETupleProj k x -> do
    x' <- synth env x
    let parts = \case { Pair _ b -> 1 + parts b; _ -> 1 :: Int }
        n = parts (exprType x')
        at i e | i == k = if k == n then e else Syn sr (EProj False e)
               | otherwise = at (i + 1) (Syn sr (EProj True e))
    when (n < 2) $ advise sr ("`proj" ++ show k ++ "` takes a part of a tuple, but this is "
                              ++ anType (exprType x') ++ ".")
    when (k > n) $ advise sr ("This tuple has " ++ show n ++ " parts, so it has no part "
                              ++ show k ++ ".")
    synth env (at 1 x)

  -- (from a tuple assignment, with its tuple of variables' source range)
  EProj isSecond x -> do
    x' <- synth env x
    case exprType x' of
      Pair t1 t2 -> done (if isSecond then t2 else t1) (EProj isSecond x')
      t | Syn _ (EVar n) <- x, isSpreadName n ->
            throwError (Surprise sr "this value" (anType t)
                         (Expected "a tuple, with a part for each of the function's parameters"))
        | otherwise -> throwError (Surprise sr "the value for this tuple of variables" (anType t)
                         (Expected "a pair, with a part for each"))

  EList [] -> advise sr "I can't tell what type of items this empty list should hold."
  EList xs -> do
    xs' <- traverse (synth env) xs
    t <- joinAll env xs'
    done (ListT t) (EList xs')

  EBin op x y -> synthBin env sr op x y

  EUn op x -> synthUn env sr op x

  EApp f x
    | Map.member f commonFunctions -> do
        x' <- synth env x
        when (isProjective (exprType x')) $ onTheSphere x'
        case joinType RealT (exprType x') of
          Just t | t /= IntegerT, isNumeric t -> done t (EApp f x')
          _ -> throwError (Surprise sr ("the argument to " ++ f) (anType (exprType x'))
                             (Expected "a real or complex number"))
    | Map.member f realFunctions -> do
        x' <- check env RealT x
        done RealT (EApp f x')
    | Map.member f roundingFunctions -> do
        x' <- check env RealT x
        done IntegerT (EApp f x')
    -- (`conj` of a tuple of numbers: part by part, as `diff_bar` needs)
    | f == "conj" -> (check env ComplexT x >>= done ComplexT . EApp f) `catchError` \err -> do
        x' <- synth env x
        if isPairT (exprType x') && isJust (numericParts sr (exprType x') (Syn sr (EVar "")))
          then tupleUnary env sr x' (Syn sr . EApp f)
          else throwError err
    | Just (ComplexFun resultTy _) <- Map.lookup f complexFunctions -> do
        x' <- check env ComplexT x
        done (typeToFS resultTy) (EApp f x')
    | otherwise -> throwError (Internal (MissingName sr f))

  EColor3 op x y z -> do
    x' <- check env RealT x
    (y', z') <- case op of
      OpRGB -> (,) <$> check env RealT y <*> check env RealT z
      OpHSV -> (,) <$> check env RealT y <*> check env RealT z
      OpHSL -> (,) <$> check env RealT y <*> check env RealT z
      _   -> (,) <$> check env ColorT y <*> check env ColorT z
    done ColorT (EColor3 op x' y' z')

  EAutocolor mode g p -> do
    -- The group number has to be written as a number, so that which
    -- groups a project uses is fixed by its script.
    g' <- case integerLiteral g of
      Just _ -> check env IntegerT g
      Nothing -> advise (synRange g) ("The group number of `" ++ autocolorModeName mode ++ "` has \
                                      \to be a plain number, like `" ++ autocolorModeName mode ++ "(0, z)`: \
                                      \it can't be computed.")
    p' <- check env ComplexT p
    done ColorT (EAutocolor mode g' p')

  -- (what's left of @diff@ after "Language.Code.Derivatives", such as
  -- the derivatives @f'(z)@ expands to, follows no variables, as
  -- @partial@ doesn't)
  EDiff x f -> synthDerivative env sr x f
  EPartial x f -> synthDerivative env sr x f

  EText xs -> do
    xs' <- traverse (check env TextT) xs
    done TextT (EText xs')

  EJoin xs -> do
    xs' <- traverse (synth env) xs
    t <- joinAll env =<< traverse listItem xs'
    let ty = ListT t
    xs'' <- sequence [ refit env ty x x'
                     | (x, x') <- zip xs xs' ]
    done ty (EJoin xs'')

  EAppend lst x -> synthCons EAppend lst x
  EPrepend lst x -> synthCons EPrepend lst x

  ERemove lst n p -> do
    lst' <- synth env lst
    t <- listItemType lst'
    env' <- bind sr n t env
    p' <- check env' BooleanT p
    done (ListT t) (ERemove lst' n p')

  EFind lst n p d -> do
    lst' <- synth env lst
    d' <- synth env d
    tl <- listItemType lst'
    t <- maybe (throwError (mismatch d' tl)) pure (joinIn env tl (exprType d'))
    lst'' <- refit env (ListT t) lst lst'
    env' <- bind sr n t env
    p' <- check env' BooleanT p
    done t (EFind lst'' n p' d')

  ETransform lst n f -> do
    lst' <- synth env lst
    t1 <- listItemType lst'
    env' <- bind sr n t1 env
    f' <- synth env' f
    done (ListT (exprType f')) (ETransform lst' n f')

  ERange x y -> do
    x' <- check env IntegerT x
    y' <- check env IntegerT y
    done (ListT IntegerT) (ERange x' y')

  ELength lst -> do
    lst' <- case lst of
      -- the length of an empty list literal is fine, whatever it holds
      Syn lsr (EList []) -> pure (Syn (lsr, ListT BooleanT) (EList []))
      _ -> synth env lst
    case exprType lst' of
      ListT _ -> done IntegerT (ELength lst')
      _ -> advise sr "The argument to `length` should be a list."

  EIndex cyc lst ix -> do
    lst' <- synth env lst
    case exprType lst' of
      TableT d it
        | cyc -> advise sr "A table can't be indexed cyclically (with `@@`): use `@`."
        | otherwise -> do
            (mp, rest) <- tableIndexParts sr (fromIntegral d) ix
            mp' <- traverse (checkPlanePoint env) mp
            rest' <- mapM (traverse (check env IntegerT)) rest
            case (length (filter isNothing rest'), mp') of
              (0, Nothing) -> done it (ETableIndex lst' (catMaybes rest'))
              (0, Just p') -> done it (ETablePoint lst' p' (catMaybes rest'))
              (1, _) -> done (ListT it) (ETableSlice lst' mp' rest')
              _ -> advise sr "A slice of a table with more than one `*` can only be copied onto \
                             \another one, as in `T @ (*, *, k) <- U @ (*, *, m)`; with one `*`, \
                             \it's a list."
      _ -> do
        t <- listItemType lst'
        ix' <- check env IntegerT ix
        done t (EIndex cyc lst' ix')

  -- Typing makes these from an index (`EIndex`), so they're only met in
  -- an expression typed once already and put back together, as the
  -- projective pass does ("Language.Code.Projective"): checked again, the
  -- same way.
  ETableIndex tbl ixs -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT _ it -> do
        ixs' <- mapM (check env IntegerT) ixs
        done it (ETableIndex tbl' ixs')
      _ -> throwError (Internal (Advice sr "a table index of something that isn't a table"))
  ETablePoint tbl p ixs -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT _ it -> do
        p' <- checkPlanePoint env p
        ixs' <- mapM (check env IntegerT) ixs
        done it (ETablePoint tbl' p' ixs')
      _ -> throwError (Internal (Advice sr "a table point of something that isn't a table"))
  ETableSlice tbl mp ixs -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT _ it -> do
        mp' <- traverse (checkPlanePoint env) mp
        ixs' <- mapM (traverse (check env IntegerT)) ixs
        done (ListT it) (ETableSlice tbl' mp' ixs')
      _ -> throwError (Internal (Advice sr "a table slice of something that isn't a table"))

  EPointIndex _ -> advise sr "`point z` only goes in a table's index, where it stands for the \
                             \first two indices: `T @ point z`, or `T @ (point z, k)`."
  ESliceAll -> advise sr "`*` stands for every index along one dimension of a table, \
                         \in the table's index: `T @ (j, *)`."

  ETableSize tbl -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT d _ -> done (tableSizeType (fromIntegral d)) (ETableSize tbl')
      _ -> advise sr "The argument to `table_size` should be a table."

  ETablePointOr tbl ix v -> case pointOf ix of
    Just p -> synth env (Syn sr (EITE (Syn sr (ETableHas tbl p)) (Syn sr (EIndex False tbl ix)) v))
    Nothing -> throwError (Internal (Advice sr "unexpected table index in `else`"))
    where pointOf = \case
            Syn _ (EPointIndex p) -> Just p
            Syn _ (EPair (Syn _ (EPointIndex p)) _) -> Just p
            _ -> Nothing

  ETableHas tbl p -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT d _ | d >= 2 -> do
        p' <- checkPlanePoint env p
        done BooleanT (ETableHas tbl' p')
      TableT _ _ -> advise sr "A 1-dimensional table has no points."
      _ -> advise sr "`z in T` asks whether a point is on a table: `T` should be a table."

  ETableCell tbl p -> do
    tbl' <- synth env tbl
    case exprType tbl' of
      TableT d _ | d >= 2 -> do
        p' <- checkPlanePoint env p
        done (tableSizeType 2) (ETableCell tbl' p')
      TableT _ _ -> advise sr "A 1-dimensional table has no points."
      _ -> advise sr "The first argument to `table_cell` should be a table."

  ETableCellPoint tbl ixs -> do
    tbl' <- synth env tbl
    case (exprType tbl', ixs) of
      (TableT d _, [ix]) | d >= 2 -> case tupleParts 2 ix of
        Just parts -> do
          parts' <- mapM (check env IntegerT) parts
          done ComplexT (ETableCellPoint tbl' parts')
        Nothing -> advise sr "A cell's place in the plane is given by its column and row: `table_point(T, (j, k))`."
      (TableT d _, _) | d >= 2 -> throwError (Internal (Advice sr "unexpected table_point"))
      (TableT _ _, _) -> advise sr "A 1-dimensional table has no points."
      _ -> advise sr "The first argument to `table_point` should be a table."

  ELet n v body -> do
    v' <- synth env v
    env' <- bind sr n (exprType v') env
    body' <- synth env' body
    done (exprType body') (ELet n v' body')

  ECall f _ -> throwError (Internal (Advice sr ("unexpanded call to " ++ f)))
  EDerivCall f _ _ -> throwError (Internal (Advice sr ("unexpanded call to " ++ f ++ "'")))

  EWiden t x -> do
    x' <- synth env x
    case joinType t (exprType x') of
      Just t' -> done t' (EWiden t x')
      -- (a tuple of numbers: each part, as a derivative's are)
      Nothing | isPairT (exprType x'), not (isPairT t) ->
        withLocal env sr x' $ \v -> maybe (notNumbers sr) pure (mapParts sr (Syn sr . EWiden t) (exprType x') v)
      Nothing -> throwError (mismatch x' t)

  EInfinity -> done ExtComplexT EInfinity

  EHomogeneous [a, b] -> do
    a' <- check env ComplexT a
    b' <- check env ComplexT b
    done ProjectiveT (EHomogeneous [a', b'])
  EHomogeneous _ -> advise sr "A point of ℙ¹ has two homogeneous coordinates, `[a : b]`: \
                              \the higher-dimensional projective spaces aren't there yet."

  EChart p -> do
    p' <- synth env p
    if isProjective (exprType p') || isNumeric (exprType p')
      then done (Pair ComplexT IntegerT) (EChart p')
      else throwError (mismatch p' ExtComplexT)

  EAffine k p -> do
    k' <- check env IntegerT k
    p' <- synth env p
    if isProjective (exprType p') || isNumeric (exprType p')
      then done ComplexT (EAffine k' p')
      else throwError (mismatch p' ExtComplexT)

  EChordal p q -> do
    p' <- synth env p
    q' <- synth env q
    case filter (\t -> not (isProjective (exprType t) || isNumeric (exprType t))) [p', q'] of
      bad : _ -> throwError (mismatch bad ExtComplexT)
      [] -> done RealT (EChordal p' q')

  EAdvice msg -> advise sr msg
  -- (only checked against a type, never synthesized: see 'pushdown')
  EZero -> advise sr "I couldn't work out what type of value this function gives."

  -- (a derivative's zero: in the shape of the value, which is typed for
  -- that alone; the integer 0 for a number, or if its type can't be had)
  EZeroLike x -> do
    shape <- (Just . exprType <$> synth env x) `catchError` \_ -> pure Nothing
    let zeros = \case
          Pair a b | Just za <- zeros a, Just zb <- zeros b -> Just (Syn sr (EPair za zb))
          t | isNumeric t -> Just (intZero sr)
          _ -> Nothing
    synth env (fromMaybe (intZero sr) (shape >>= zeros))
  EFunRef f -> advise sr ("`" ++ f ++ "` is a function, so here, without an argument, it can only be \
                          \given to a function or a code block, as one of its arguments.")
  ELambda{} -> advise sr "This is a function, so it can only be given to a function or a code \
                         \block, as one of its arguments."
  ECompose{} -> advise sr "This is a function, so it can only be applied to an argument, \
                          \like `(f ∘ g)(x)`, or given to a function or a code block, as one of its arguments."
  EDerivOf{} -> advise sr "I couldn't work out the function to differentiate here."

  where
    done :: FSType -> ExprF TExpr -> TC TExpr
    done t n = pure (Syn (sr, t) n)

    synthCons mk lst x = do
      lst' <- synth env lst
      x' <- synth env x
      tl <- listItemType lst'
      t <- maybe (throwError (mismatch x' tl)) pure (joinIn env tl (exprType x'))
      lst'' <- refit env (ListT t) lst lst'
      done (ListT t) (mk lst'' x')

-- | The value of an integer expression made of integer constants alone
-- (like @-8@, or @1 - 3@), if it is one.
constantInteger :: Expr -> Maybe Integer
constantInteger e = case synNode e of
  _ | Just n <- integerLiteral e -> Just n
  EUn OpNeg x -> negate <$> constantInteger x
  EBin op x y -> do
    a <- constantInteger x
    b <- constantInteger y
    case op of
      OpAdd -> Just (a + b)
      OpSub -> Just (a - b)
      OpMul -> Just (a * b)
      OpIDiv -> Just (a `euclidDiv` b)
      _ -> Nothing
  _ -> Nothing

synthBin :: TypeEnv -> SourceRange -> BinOp -> Expr -> Expr -> TC TExpr
synthBin env sr op x y = case op of
  OpAdd -> arith Nothing
  OpSub -> arith Nothing
  OpMul -> arith Nothing
  OpDiv -> arith (Just RealT)
  -- (a power of integers is an integer, unless its exponent is a
  -- negative constant: then it's a fraction, so it's real)
  OpPow -> do
    (x', y', t) <- numericPair
    when (t == ExtComplexT && (exprType y' /= IntegerT || isNothing (constantInteger y))) $
      advise (synRange y) "A power of a point of Ĉ needs a whole number for its exponent, \
                          \written as a number: `w^2`, or `w^-1`."
    done (if t == IntegerT && maybe False (< 0) (constantInteger y) then RealT else t) x' y'

  OpIDiv -> do
    x' <- check env IntegerT x
    y' <- check env IntegerT y
    done IntegerT x' y'

  OpMod -> do
    (x', y', t) <- numericPair
    unless (t `elem` [IntegerT, RealT]) $ throwError
      (Surprise sr "the result of a modulo operation" (anType t)
        (Expected "an integer or real number"))
    done t x' y'

  OpOr  -> logical
  OpAnd -> logical

  OpExactEq -> do
    (x', y', _) <- sphereEq `catchTypeError` \_ ->
      advise sr "Arguments to ≡ must be real or complex numbers."
    done BooleanT x' y'

  OpApproxEq  -> approx id
  OpApproxNEq -> approx (Syn (sr, BooleanT) . EUn OpNot)

  OpLt -> comparison
  OpGt -> comparison
  OpLe -> comparison
  OpGe -> comparison

  where
    done t x' y' = pure (Syn (sr, t) (EBin op x' y'))

    numericPair = do
      x' <- synth env x
      y' <- synth env y
      numericPairOf x' y'

    numericPairOf x' y' =
      case joinType (exprType x') (exprType y') of
        Just t | isNumeric t -> pure (x', y', t)
        -- arithmetic in Ĉ (see "Language.Code.Projective")
        Just ExtComplexT | op `elem` [OpAdd, OpSub, OpMul, OpDiv, OpPow] -> pure (x', y', ExtComplexT)
        _ | any ((== ProjectiveT) . exprType) [x', y'] ->
              advise sr "A point of ℙ¹ has no arithmetic: work with its homogeneous coordinates \
                        \(`[a : b] := p` and construct a new point `[F : G]` with both parts of the same degree), \
                        \or make it a point of Ĉ, `(p : Ĉ)`."
        _ | (bad : _) <- filter (isProjective . exprType) [x', y'] -> onTheSphere bad
        _ | OpMul <- op, Syn _ (EVar n) <- x, isOwnableBuiltin n -> ownBuiltin n
        _ -> throwError $ case filter (not . isNumeric . exprType) [x', y'] of
          bad : _ -> mismatchNumeric bad
          [] -> mismatch y' (exprType x')

    -- two points of the sphere (or a point and a number) for an equality
    sphereEq = do
      x' <- synth env x
      y' <- synth env y
      let ok t = isProjective t || isNumeric t
      if any (isProjective . exprType) [x', y'] && all (ok . exprType) [x', y']
        then pure (x', y', ExtComplexT)
        else numericPair

    ownBuiltin :: String -> TC a
    ownBuiltin n = advise sr ("`" ++ n ++ "` is this script's own variable here, not the built-in, \
                              \so `" ++ n ++ "(...)` multiplies it by what's in the parentheses.")

    mismatchNumeric t = Surprise (synRange t) (describe (synNode t))
                          (anType (exprType t)) (Expected "a number")

    -- (tuples of numbers: part by part, see 'tupleArith')
    arith atLeast = do
      x0 <- synth env x
      y0 <- synth env y
      case (op, x, synNode y) of
        -- (`max(a, b)`, with the script's own `max`: not a product)
        (OpMul, Syn _ (EVar n), EPair{}) | isOwnableBuiltin n -> ownBuiltin n
        _ -> pure ()
      if isPairT (exprType x0) || isPairT (exprType y0) then tupleArith env sr op x0 y0 else do
        (x', y', t0) <- numericPairOf x0 y0
        let t = fromMaybe t0 (atLeast >>= joinType t0)
        done t x' y'

    logical = do
      x' <- check env BooleanT x
      y' <- check env BooleanT y
      done BooleanT x' y'

    comparison = do
      (x', y', t) <- numericPair `catchTypeError` \_ -> notReal
      unless (t `elem` [IntegerT, RealT]) notReal
      done BooleanT x' y'
    notReal :: TC a
    notReal = advise sr "Arguments to a comparison must be integers or real numbers."

    -- Integers and truth values are compared exactly; other numbers are
    -- compared up to the vanishing radius, as @(x - y) vanishes@.
    approx wrap = do
      x' <- synth env x
      y' <- synth env y
      case (exprType x', exprType y') of
        (IntegerT, IntegerT) -> done BooleanT x' y'
        (BooleanT, BooleanT) -> done BooleanT x' y'
        -- points of the sphere, compared by the chordal distance between
        -- them (see "Language.Code.Projective")
        (tx, ty) | isProjective tx || isProjective ty
                 , all (\t -> isProjective t || isNumeric t) [tx, ty] -> do
          unless (Map.member internalVanishingRadius (tyVars env)) $
            throwError (MissingName sr internalVanishingRadius)
          pure (wrap (Syn (sr, BooleanT) (EBin OpApproxEq x' y')))
        (tx, ty) | Just t <- joinType tx ty, isNumeric t -> do
          unless (Map.member internalVanishingRadius (tyVars env)) $
            throwError (MissingName sr internalVanishingRadius)
          let delta = Syn (sr, t) (EBin OpSub x' y')
          pure (wrap (Syn (sr, BooleanT) (EUn OpVanishes delta)))
        -- Tuples of numbers are compared by the distance between them
        -- (as in the plane, for a pair of reals), with each value held in
        -- a fresh local so that it's computed once.
        (tx, ty) | a : b : _ <- freshLocals env
                 , Just diffs <- partDifferences sr tx ty (Syn sr (EVar a)) (Syn sr (EVar b)) -> do
          unless (Map.member internalVanishingRadius (tyVars env)) $
            throwError (MissingName sr internalVanishingRadius)
          let r = Syn sr (EVar internalVanishingRadius)
              near = Syn sr (EBin OpLt (sumOfSquares sr diffs) (Syn sr (EBin OpMul r r)))
          wrap <$> synth env (Syn sr (ELet a x (Syn sr (ELet b y near))))
        _ -> advise sr ("Arguments to " ++ (if op == OpApproxEq then "=" else "≠")
                        ++ " must be of some comparable type.")

synthUn :: TypeEnv -> SourceRange -> UnOp -> Expr -> TC TExpr
synthUn env sr op x = case op of
  OpNeg -> do
    x' <- synth env x
    if isPairT (exprType x') then tupleUnary env sr x' (Syn sr . EUn OpNeg) else do
     when (exprType x' == ProjectiveT) $
       advise sr "A point of ℙ¹ has no arithmetic: negate one of its homogeneous coordinates, \
                 \or make it a point of Ĉ, `(p : Ĉ)`."
     unless (isNumeric (exprType x') || exprType x' == ExtComplexT) $ throwError
       (Surprise sr "the result of negation" (anType (exprType x')) (Expected "of some numeric type"))
     done (exprType x') x'

  OpNot -> check env BooleanT x >>= done BooleanT

  OpAbs -> do
    x' <- synth env x
    case exprType x' of
      IntegerT -> done IntegerT x'
      RealT    -> done RealT x'
      ComplexT -> done RealT x'
      -- (a tuple of numbers: its length, as in the plane)
      Pair{} -> tupleNorm env sr x'
      t | isProjective t -> onTheSphere x'
      _ -> advise sr "The argument to |·| is not a real or complex number"

  OpEscapes  -> radius internalEscapeRadius "escapes"
  OpVanishes -> radius internalVanishingRadius "vanishes"
  -- every `stops` in a loop's condition was rewritten away
  -- ("Language.Code.Stops"), so this one is somewhere else
  OpStops -> advise sr "`stops` can only be used in a loop's condition, as in `until z stops`."
  -- Similarly, every `previous` in a loop body was
  -- rewritten away.
  OpPrevious -> advise sr "`previous` can only be used inside a loop."

  OpInvert -> check env ColorT x >>= done ColorT

  where
    done t x' = pure (Syn (sr, t) (EUn op x'))

    radius name kw = do
      let notNumber :: TC a
          notNumber = advise sr ("The argument to `" ++ kw ++ "` should be a real or complex number, \
                                 \or a tuple of numbers.")
      x' <- synth env x `catchTypeError` \_ -> notNumber
      case Map.lookup name (tyVars env) of
        Just RealT -> pure ()
        Just t -> throwError (Surprise sr name (anType t) (Expected (anType RealT)))
        Nothing -> throwError (MissingName sr name)
      if isNumeric (exprType x') || isProjective (exprType x') then done BooleanT x' else
        -- A tuple of numbers is measured by its length (as in the plane,
        -- for a pair of reals), with the tuple held in a fresh local.
        case freshLocals env of
          n : _ | Just parts <- numericParts sr (exprType x') (Syn sr (EVar n)) -> do
            let r = Syn sr (EVar name)
                r2 = Syn sr (EBin OpMul r r)
                len2 = sumOfSquares sr parts
                cmp | op == OpEscapes = EBin OpLt r2 len2
                    | otherwise = EBin OpLt len2 r2
            synth env (Syn sr (ELet n x (Syn sr cmp)))
          _ -> notNumber

------------------------------------------------------
-- Tuple arithmetic
------------------------------------------------------

-- Arithmetic on tuples of numbers (nested pairs of integers, reals and
-- complex numbers) is done part by part: `v + w` and `v - w` for tuples
-- of the same shape, `h v`, `v h` and `v / h` for a number h, `-v`, and
-- `|v|` for the length. Each tuple is held in a fresh local, of the type
-- it already has, so that it's computed (and typed) once; only the
-- part-by-part expression made from the locals is typed here.

isPairT :: FSType -> Bool
isPairT = \case { Pair{} -> True; _ -> False }

-- | @v + w@, @v - w@, @h v@, @v h@, or @v / h@, with at least one of the
-- operands (already typed) a tuple.
tupleArith :: TypeEnv -> SourceRange -> BinOp -> TExpr -> TExpr -> TC TExpr
tupleArith env sr op x' y' = withLocals2 env sr x' y' $ \a b ->
  case (op, isPairT tx, isPairT ty) of
    _ | not (all numbers [tx, ty]) -> notNumbers sr
    (_, True, True) | op `elem` [OpAdd, OpSub] ->
      maybe (advise sr "These tuples have different shapes.") pure (zipParts sr bin tx ty a b)
    (OpMul, True, True) -> advise sr "Two tuples can't be multiplied."
    (_, True, False) | op `elem` [OpMul, OpDiv], isNumeric ty -> scaled tx (`bin` b) a
    (OpMul, False, True) | isNumeric tx -> scaled ty (a `bin`) b
    (OpDiv, False, True) -> advise sr "A number can't be divided by a tuple."
    _ | op `elem` [OpAdd, OpSub] ->
      advise sr ("A tuple and a number can't be " ++ (if op == OpAdd then "added." else "subtracted."))
    _ -> notNumbers sr
  where
    tx = exprType x'
    ty = exprType y'
    bin p q = Syn sr (EBin op p q)
    numbers t = isJust (numericParts sr t (Syn sr (EVar "")))
    scaled t f v = maybe (notNumbers sr) pure (mapParts sr f t v)

-- | The integer 0, as a derivative's zero is.
intZero :: SourceRange -> Expr
intZero sr = Syn sr (ELit "0" (SomeHaskellType IntegerType 0))

-- | Tuples of numbers of the same shape, joined part by part.
tupleJoin :: FSType -> FSType -> Maybe FSType
tupleJoin a b = case (a, b) of
  (Pair a1 a2, Pair b1 b2) -> Pair <$> tupleJoin a1 b1 <*> tupleJoin a2 b2
  _ | isNumeric a, isNumeric b -> joinType a b
    | otherwise -> Nothing

-- | A tuple of numbers (already typed) converted to a tuple of the same
-- shape whose parts are at least as big, part by part.
widenTuple :: TypeEnv -> SourceRange -> FSType -> TExpr -> TC TExpr
widenTuple env sr ty x' = withLocal env sr x' $ \a ->
  maybe (notNumbers sr) pure (go ty a)
  where
    go t e = case t of
      Pair t1 t2 -> (\p q -> Syn sr (EPair p q)) <$> go t1 (Syn sr (EProj False e))
                                                 <*> go t2 (Syn sr (EProj True e))
      _ | isNumeric t -> Just (Syn sr (EWiden t e))
        | otherwise -> Nothing

-- | @-v@, for a tuple (already typed): the function on each part.
tupleUnary :: TypeEnv -> SourceRange -> TExpr -> (Expr -> Expr) -> TC TExpr
tupleUnary env sr x' f = withLocal env sr x' $ \a ->
  maybe (notNumbers sr) pure (mapParts sr f (exprType x') a)

-- | @|v|@, for a tuple (already typed): its length.
tupleNorm :: TypeEnv -> SourceRange -> TExpr -> TC TExpr
tupleNorm env sr x' = withLocal env sr x' $ \a ->
  case numericParts sr (exprType x') a of
    Just parts -> pure (Syn sr (EApp "sqrt" (sumOfSquares sr parts)))
    Nothing -> notNumbers sr

notNumbers :: SourceRange -> TC a
notNumbers sr = advise sr "Only tuples of numbers have arithmetic."

-- | Values (already typed) held in fresh locals for an expression built
-- from them: a variable is used as it is, anything else gets a local,
-- named so as not to shadow a name it (or the other values) uses.
withLocal :: TypeEnv -> SourceRange -> TExpr -> (Expr -> TC Expr) -> TC TExpr
withLocal env sr v build = withLocals env sr [v] $ \case
  [a] -> build a
  _ -> error "withLocal"

withLocals2 :: TypeEnv -> SourceRange -> TExpr -> TExpr -> (Expr -> Expr -> TC Expr) -> TC TExpr
withLocals2 env sr v w build = withLocals env sr [v, w] $ \case
  [a, b] -> build a b
  _ -> error "withLocals2"

withLocals :: TypeEnv -> SourceRange -> [TExpr] -> ([Expr] -> TC Expr) -> TC TExpr
withLocals env sr vals build = do
  let used = foldMap exprNames vals
      names = [ n | n <- freshLocals env, Set.notMember n used ]
      go [] _ = pure ([], [])
      go (v : vs) ns = case synNode v of
        EVar n -> do { (es, ls) <- go vs ns; pure (Syn sr (EVar n) : es, ls) }
        _ | n : ns' <- ns -> do { (es, ls) <- go vs ns'; pure (Syn sr (EVar n) : es, (n, v) : ls) }
          | otherwise -> error "withLocals: no fresh names"
  (refs, locals) <- go vals names
  env' <- foldM (\e (n, v) -> bind sr n (exprType v) e) env locals
  body <- build refs >>= synth env'
  pure (foldr (\(n, v) b -> Syn (sr, exprType b) (ELet n v b)) body locals)

-- | A function on each number in a tuple of numbers of the given type.
mapParts :: SourceRange -> (Expr -> Expr) -> FSType -> Expr -> Maybe Expr
mapParts sr f t e = case t of
  Pair a b -> (\p q -> Syn sr (EPair p q)) <$> mapParts sr f a (Syn sr (EProj False e))
                                           <*> mapParts sr f b (Syn sr (EProj True e))
  _ | isNumeric t -> Just (f e)
    | otherwise -> Nothing

-- | A function on the numbers in the same places of two tuples of
-- numbers of the same shape.
zipParts :: SourceRange -> (Expr -> Expr -> Expr) -> FSType -> FSType -> Expr -> Expr -> Maybe Expr
zipParts sr f s t x y = case (s, t) of
  (Pair a b, Pair c d) ->
    (\p q -> Syn sr (EPair p q)) <$> zipParts sr f a c (proj False x) (proj False y)
                                 <*> zipParts sr f b d (proj True x) (proj True y)
  _ | isNumeric s, isNumeric t -> Just (f x y)
    | otherwise -> Nothing
  where proj isSecond e = Syn sr (EProj isSecond e)

------------------------------------------------------
-- Utilities
------------------------------------------------------

-- | Names for locals that rewrites introduce, not yet in use. (No script
-- can write a name starting with @#@.)
freshLocals :: TypeEnv -> [String]
freshLocals env = [ n | k <- [0 :: Int ..], let n = "#tuple " ++ show k
                      , Map.notMember n (tyVars env) ]

-- | The numbers making up a tuple of numbers (nested pairs of integers,
-- reals, and complex numbers) of the given type, each as an expression
-- taking the given value apart; 'Nothing' for any other type.
numericParts :: SourceRange -> FSType -> Expr -> Maybe [Expr]
numericParts sr t e = case t of
  Pair a b -> (++) <$> numericParts sr a (Syn sr (EProj False e))
                   <*> numericParts sr b (Syn sr (EProj True e))
  _ | isNumeric t -> Just [e]
    | otherwise -> Nothing

-- | The part-by-part differences of two tuples of numbers of the same
-- shape.
partDifferences :: SourceRange -> FSType -> FSType -> Expr -> Expr -> Maybe [Expr]
partDifferences sr s t x y = case (s, t) of
  (Pair a b, Pair c d) ->
    (++) <$> partDifferences sr a c (proj False x) (proj False y)
         <*> partDifferences sr b d (proj True x) (proj True y)
  _ | isNumeric s, isNumeric t -> Just [Syn sr (EBin OpSub x y)]
    | otherwise -> Nothing
  where proj isSecond e = Syn sr (EProj isSecond e)

-- | The sum of the squares of some numbers' absolute values.
sumOfSquares :: SourceRange -> [Expr] -> Expr
sumOfSquares sr = foldr1 (\a b -> Syn sr (EBin OpAdd a b)) . map square
  where square e = let m = Syn sr (EUn OpAbs e) in Syn sr (EBin OpMul m m)

bind :: SourceRange -> String -> FSType -> TypeEnv -> TC TypeEnv
bind sr n t env
  | Map.member n (tyVars env) = throwError (AlreadyDefined sr n)
  | otherwise = pure env { tyVars = Map.insert n t (tyVars env) }

listItem :: TExpr -> TC TExpr
listItem t = case exprType t of
  ListT it -> pure (Syn (synRange t, it) (synNode t))
  _ -> throwError (Surprise (synRange t) (describe (synNode t))
                    (anType (exprType t)) (Expected "some kind of list"))

listItemType :: TExpr -> TC FSType
listItemType = fmap exprType . listItem

-- | Join the types of a non-empty list of typed nodes.
joinAll :: TypeEnv -> [TExpr] -> TC FSType
joinAll env = \case
  [] -> throwError (Internal (Advice NoSourceRange "joinAll: no items"))
  (x : xs) -> foldM step (exprType x) xs
  where
    step t x = maybe (throwError (mismatch x t)) pure (joinIn env t (exprType x))

joinIn :: TypeEnv -> FSType -> FSType -> Maybe FSType
joinIn env = if tyLenient env then structuralJoin else joinType

-- | Like 'joinType', but also joining the item types of lists and the
-- components of pairs.
structuralJoin :: FSType -> FSType -> Maybe FSType
structuralJoin a b = case (a, b) of
  (ListT x, ListT y) -> ListT <$> structuralJoin x y
  (Pair x1 x2, Pair y1 y2) -> Pair <$> structuralJoin x1 y1 <*> structuralJoin x2 y2
  _ -> joinType a b

-- | Make an already-synthesized node fit a (larger) type, by checking the
-- original expression again at that type. In lenient mode, a node that
-- can't be made to fit is assumed to have the type anyway.
refit :: TypeEnv -> FSType -> Expr -> TExpr -> TC TExpr
refit env ty x x'
  | exprType x' == ty = pure x'
  | otherwise = check env ty x `catchError` \err ->
      if tyLenient env then pure (Syn (synRange x', ty) (synNode x')) else throwError err

-- | How to refer to a node in an error message.
-- | What a variable made when calls are expanded holds, in the script's
-- words: @[internal] f.a #3@ is f's parameter a, and a function written
-- in place's parameter (@[internal] tag.w \@r:c@, with a tag that may be
-- an internal name too) is the parameter w.
internalDescription :: String -> Maybe String
internalDescription n
  | Just rest <- stripPrefix "[internal] " n = Just (described (splitOn '.' (unprefixed rest)))
  | otherwise = Nothing
  where
    -- (a function's name has no ` #k` after it: one that does is the tag
    -- of a function written in place)
    described parts = case reverse parts of
      p : f : _ | isName (stripSuffixes p), isName (unstd f) -> unstd f ++ "'s parameter " ++ stripSuffixes p
      p : _ : _ | isName (stripSuffixes p) -> "the parameter " ++ stripSuffixes p
      _ -> "this value"
    unstd f = fromMaybe f (stripPrefix "[std] " f)
    unprefixed s = maybe s unprefixed (stripPrefix "[internal] " s)
    -- (` #3`, or ` @1:17`)
    stripSuffixes = takeWhile (/= ' ')  . dropWhile (== ' ')
    isName w = not (null w) && all (\c -> isAlphaNum c || c == '_' || c == '\'') w
    splitOn c s = case break (== c) s of
      (a, _ : b) -> a : splitOn c b
      (a, []) -> [a]

describe :: ExprF r -> String
describe = \case
  ELit d _ -> d
  EVar n | isOwnableBuiltin n -> n ++ " (this script's own variable here, not the built-in)"
         | Just w <- eventPointWord n -> "`" ++ w ++ "`"
         | Just d <- internalDescription n -> d
         | otherwise -> n
  ECast{} -> "this conversion"
  EITE{} -> "this if/then/else expression"
  EPair{} -> "this ordered pair"
  EList{} -> "this list"
  EBin op _ _ -> case op of
    OpOr -> "the result of a disjunction"
    OpAnd -> "the result of a conjunction"
    OpMod -> "the result of a modulo operation"
    OpPow -> "this power"
    _ | op `elem` [OpExactEq, OpApproxEq, OpApproxNEq] -> "the result of an equality check"
      | op `elem` [OpLt, OpGt, OpLe, OpGe] -> "the result of a comparison"
      | otherwise -> "the result of an arithmetic operation"
  EUn op _ -> case op of
    OpNeg -> "the result of negation"
    OpNot -> "the result of a logical negation"
    OpAbs -> "the result of |·|"
    OpEscapes -> "the result of `escapes`"
    OpVanishes -> "the result of `vanishes`"
    OpStops -> "the result of `stops`"
    OpPrevious -> "the result of `previous`"
    _ -> "this color"
  EApp f _ -> "the result of " ++ f
  EColor3{} -> "this color"
  EAutocolor{} -> "this color"
  EDiff{} -> "the result of a derivative"
  EPartial{} -> "the result of a derivative"
  EText{} -> "this text"
  EJoin{} -> "the result of a join operation"
  EAppend{} -> "the result of an append operation"
  EPrepend{} -> "the result of a prepend operation"
  ERemove{} -> "the result of a remove operation"
  EFind{} -> "the result of a find operation"
  ETransform{} -> "the result of a transform operation"
  ERange{} -> "the result of a range operation"
  ELength{} -> "the result of a length operation"
  EIndex{} -> "this list item"
  ETableIndex{} -> "this table entry"
  ETablePoint{} -> "this table entry"
  ETableSlice{} -> "this slice of a table"
  EPointIndex{} -> "this point"
  ESliceAll -> "this `*`"
  ETableSize{} -> "this table's size"
  ETablePointOr{} -> "this table entry"
  ETableHas{} -> "whether this point is on the table"
  ETableCell{} -> "this table cell"
  ETableCellPoint{} -> "this table cell's point"
  ELet{} -> "the result of this expression"
  ECall f _ -> "the result of " ++ f
  EDerivCall f order _ -> "the result of " ++ f ++ replicate order '\''
  EWiden{} -> "this value"
  EProj{} -> "this part of a pair"
  ETupleProj k _ -> "this part of a tuple (`proj" ++ show k ++ "`)"
  EAdvice{} -> "this expression"
  EZero -> "this function's value"
  EZeroLike{} -> "this derivative"
  EInfinity -> "∞"
  EHomogeneous{} -> "this point"
  EChart{} -> "the result of chart"
  EAffine{} -> "the result of affine"
  EChordal{} -> "the result of chordal"
  EFunRef f -> "the function " ++ f
  ELambda{} -> "this function"
  ECompose{} -> "this function"
  EDerivOf{} -> "this derivative"

-- | The parts of a tuple written out with @n@ components (@(a, b, c)@ is
-- @(a, (b, c))@), or the expression itself when @n@ is 1.
tupleParts :: Int -> Expr -> Maybe [Expr]
tupleParts n e
  | n <= 1 = Just [e]
  | otherwise = case e of
      Syn _ (EPair a b) -> (a :) <$> tupleParts (n - 1) b
      _ -> Nothing

-- | A table's index, split into its parts: a point standing for the
-- first two indices, if there is one, and then the rest of them, each an
-- integer or a @*@ ('Nothing'). There must be one per dimension (the
-- point counting for two).
tableIndexParts :: SourceRange -> Int -> Expr -> TC (Maybe Expr, [Maybe Expr])
tableIndexParts sr d ix = do
  let firstPart = case ix of
        Syn _ (EPair a _) -> a
        _ -> ix
      point = case firstPart of
        Syn _ (EPointIndex p) -> Just p
        _ -> Nothing
      count = if isJust point then d - 1 else d
  when (isJust point && d < 2) $
    advise sr "A 1-dimensional table has no points: index it with an integer, `T @ k`."
  parts <- case tupleParts count ix of
    Just parts | count >= 1 -> pure parts
    _ -> advise sr (howToIndex d)
  rest <- forM (if isJust point then drop 1 parts else parts) $ \case
    Syn _ ESliceAll -> pure Nothing
    Syn psr (EPointIndex _) -> advise psr "`point z` stands for a table's first two indices, so it has to come first, like `T @ (point z, k)`."
    e -> pure (Just e)
  pure (point, rest)

-- | How to index a table with some number of dimensions.
howToIndex :: Int -> String
howToIndex d
  | d == 1 = "A 1-dimensional table is indexed by one integer: `T @ k`."
  | d == 2 = "A 2-dimensional table is indexed by two integers, written out as a tuple, \
             \`T @ (j, k)`, or by a point, `T @ point z`."
  | otherwise = "A " ++ show d ++ "-dimensional table is indexed by " ++ show d
                ++ " integers, written out as a tuple, `T @ (" ++ intercalate ", " (take d names)
                ++ ")`, or by a point and " ++ show (d - 2) ++ " more, `T @ (point z, "
                ++ intercalate ", " (take (d - 2) (drop 2 names)) ++ ")`."
  where names = map pure "jkmnpqrs" ++ [ "i" ++ show i | i <- [9 :: Int ..] ]

-- | The type of a table's size: an integer for each dimension, as a tuple
-- (@(a, (b, c))@ for three), or just one integer.
tableSizeType :: Int -> FSType
tableSizeType n
  | n <= 1 = IntegerT
  | otherwise = Pair IntegerT (tableSizeType (n - 1))
