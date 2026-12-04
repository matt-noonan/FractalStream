-- | @&@ parameters: a function's or code block's parameter written @&x@ is
-- the caller's variable itself, by another name, not a copy (see
-- "Language.Code.Procedures", "Language.Code.FunctionBlocks" and
-- "Language.Code.Typecheck.Functions", which put the caller's variable in
-- its place). So a call means exactly what the body would mean written
-- out in place, with the caller's variable for each @&@ parameter: a
-- code block can set it, and @diff(w, x)@ is by it.
--
-- Before anything is expanded, while the script is as it was written,
-- this checks that
--
-- * each @&@ parameter is given a variable, written as one where the call
--   is (not a parameter of a function written in place, @w -> f(w)@,
--   which stands for whatever it's applied to), and
-- * a function with an @&@ parameter is only ever called: it can't be
--   given to a function or code block, or composed with @∘@, since what
--   it's applied to there isn't a variable written where it's called.
module Language.Code.ByName
  ( checkByName
  ) where

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Set as Set

import Language.Typecheck
import Language.Parser.SourceRange
import Language.Code.Syntax
import Language.Value.Syntax

-- | The parameters of each function and code block in scope.
type Defs = Map String [Param]

checkByName :: Stmt -> TC ()
checkByName = stmt Map.empty

stmt :: Defs -> Stmt -> TC ()
stmt defs (Stmt sr node) = case node of
  SBlock body -> block defs body
  SIf c yes no -> expr defs c >> stmt defs yes >> stmt defs no
  SLoop _ c lim body -> expr defs c >> mapM_ (expr defs) lim >> stmt defs body
  SForEach _ _ body -> stmt defs body
  SWithFirst _ p _ body fallback -> expr defs p >> stmt defs body >> mapM_ (stmt defs) fallback
  SProc _ _ body -> stmt defs body
  SFunction _ _ body -> stmt defs body
  SFun _ _ e -> expr defs e
  SRun name arg -> do
    forM_ (Map.lookup name defs) $ \ps -> arguments sr ps (maybe [] (: []) arg)
    mapM_ (expr defs) arg
  _ -> mapM_ (expr defs) (ownExprs node)

-- (a definition is in scope for the rest of its block, and in what
-- follows it in the blocks inside)
block :: Defs -> [Stmt] -> TC ()
block defs = \case
  [] -> pure ()
  s@(Stmt _ node) : rest -> do
    let defs' = case node of
          SFun f ps _ -> Map.insert f ps defs
          SFunction f ps _ -> Map.insert f ps defs
          SProc f ps _ -> Map.insert f ps defs
          _ -> defs
    -- (a function's body sees itself, as far as this goes: it can't call
    -- itself, which is said elsewhere)
    stmt defs' s
    block defs' rest

-- | The expressions a statement has of its own (not in the statements
-- inside it).
ownExprs :: StmtF -> [Expr]
ownExprs = \case
  SDecl _ _ e -> [e]
  SSet _ e -> [e]
  SDeclTuple _ e -> [e]
  SSetTuple _ e -> [e]
  SDeclHomogeneous _ e -> [e]
  SIterate _ e _ c lim -> e : c : maybeToList lim
  SSetTable _ ix v -> [ix, v]
  SResize _ sz fill -> sz : maybeToList fill
  SAllocate _ sz corners fill -> sz : maybe [] (\(p, q) -> [p, q]) corners ++ maybeToList fill
  SDraw d -> case d of
    DrawPointAt p -> [p]
    DrawCircleAt _ c r _ -> [c, r]
    DrawRectFrom _ a b -> [a, b]
    DrawLineFrom a b -> [a, b]
    UseStroke c -> [c]
    UseFill c -> [c]
    EraseAll -> []
    WriteAt t p -> [t, p]
  _ -> []

expr :: Defs -> Expr -> TC ()
expr defs = go Set.empty
  where
    go bound (Syn sr node) = case node of
      ECall f args -> do
        forM_ (Map.lookup f defs) $ \ps -> argumentsIn bound sr ps args
        mapM_ (go bound) args
      EDerivCall f _ args -> do
        forM_ (Map.lookup f defs) $ \ps -> argumentsIn bound sr ps args
        mapM_ (go bound) args
      EFunRef f | Just ps <- Map.lookup (dropPrimes f) defs, any paramByName ps ->
        advise sr ("`" ++ dropPrimes f ++ "` has an `&` parameter, so it can only be called, \
                   \not given as a function.")
      ELambda ps b -> go (bound <> Set.fromList ps) b
      ELet n v b -> go bound v >> go (Set.insert n bound) b
      ERemove lst n p -> go bound lst >> go (Set.insert n bound) p
      EFind lst n p d -> go bound lst >> go (Set.insert n bound) p >> go bound d
      ETransform lst n f -> go bound lst >> go (Set.insert n bound) f
      _ -> mapM_ (go bound) node

    dropPrimes = reverse . dropWhile (== '\'') . reverse

-- | Check a call's arguments for its @&@ parameters.
arguments :: SourceRange -> [Param] -> [Expr] -> TC ()
arguments = argumentsIn Set.empty

argumentsIn :: Set String -> SourceRange -> [Param] -> [Expr] -> TC ()
argumentsIn bound sr ps args
  | not (any paramByName ps) = pure ()
  | otherwise = case spread args of
      Just written -> sequence_ [ argument p a | (Param p True, a) <- zip ps written ]
      -- (the wrong number of arguments is said elsewhere)
      Nothing -> pure ()
  where
    n = length ps
    -- (the arguments, written out: several, or one tuple of them)
    spread = \case
      as | length as == n -> Just as
      [Syn _ (ETuple as)] | length as == n -> Just as
      _ -> Nothing
    argument p (Syn asr a) = case a of
      EVar v | Set.member v bound ->
        advise (here asr) ("The argument for `&" ++ p ++ "` must be a variable: `" ++ v
                           ++ "` is a parameter of the function written here.")
             | otherwise -> pure ()
      _ -> advise (here asr) ("The argument for `&" ++ p ++ "` must be a variable.")
    here asr = if asr == NoSourceRange then sr else asr
