-- | Removing the code whose results are never used.
--
-- A viewer's code is run for every pixel, and all that comes of it is the
-- pixel's @color@ (a colorizer's code, which reads @z@ or @iterations@ to
-- set it, has been added to the end of the viewer's by then). Anything
-- else it works out that @color@ doesn't depend on is wasted work: a
-- derivative left over from an experiment, a value a colorizer would have
-- used but the one chosen doesn't, a list of an orbit's points that
-- nothing reads. 'eliminateDeadCode' takes it out, so that a script only
-- pays for what its results need, whichever backend runs it. (LLVM, say,
-- deletes some dead code itself, but not a list it would have built, and
-- the web version's engine deletes less.)
--
-- This is a liveness analysis, done backwards through the code: a
-- variable is /live/ at a point if what happens after it may read the
-- value it has there. An assignment to a variable that isn't live
-- afterwards is removed, as is a declaration of a variable that nothing
-- after it mentions (one whose first value is never read, but that is
-- assigned again later, keeps its declaration, starting out as zero).
-- Then statements left with nothing to do go too: an @if@ with empty
-- branches, a loop with an empty body (unless its iteration count or
-- whether it got stuck is read afterwards), a function nothing calls.
--
-- It works on code whose @run@s, @stops@, tuples and derivatives have
-- been expanded and whose declarations' types have been inferred (see
-- "Language.Code.Typecheck"). It's conservative where that's simplest:
--
-- * Variables are told apart by name alone, so two variables with the
--   same name in different scopes count as one, and binders inside
--   expressions are ignored (see 'exprNames'): either way, more is kept.
-- * A call to a function reads everything the function's body mentions
--   (except its parameters), and the functions it calls in turn, since
--   the body is put in place of the call.
-- * An expression using an autocolor table (which may add a point to
--   it, and so change the colors of other pixels) is always kept.
-- * Statements a viewer can't have (drawing, changing a table) are kept,
--   as are any that should have been expanded already.
--
-- What's removed can't fail at run time any more, of course: a dead
-- @xs \@ 10@ on a list of 3 items no longer reports the bad index.
module Language.Code.DeadCode
  ( eliminateDeadCode
  ) where

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Set as Set
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Monoid (Any(..))

import Language.Type
import Language.Code.Syntax
import Language.Value.Syntax
import Language.Value.Builtins (internalIterations, internalStuck)

-- | Remove the code that the given names (the code's results: a viewer's
-- @color@) don't depend on. 'Nothing' if there was nothing to remove.
eliminateDeadCode :: Set String -> Stmt -> Maybe Stmt
eliminateDeadCode results code = case runWriter (stmt funs results code) of
  (_, Any False) -> Nothing
  ((Nothing, _), _) -> Just (Stmt (stmtRange code) SPass)
  ((Just code', _), _) -> Just code'
  where
    funs = functionReads code

-- | Each removal says so, so that unchanged code can be told apart.
type DCE = Writer Any

removed :: DCE ()
removed = tell (Any True)

-- | For each function the code defines, everything its body mentions
-- (except its parameters), including what the functions it calls
-- mention. (Functions with the same name in different places are taken
-- together.)
functionReads :: Stmt -> Map String (Set String)
functionReads code = closure direct
  where
    direct = Map.fromListWith (<>) (defs code)
    defs (Stmt _ node) = case node of
      SFun f params body -> [(f, exprNames body `Set.difference` Set.fromList (paramNames params))]
      SBlock body -> concatMap defs body
      SIf _ yes no -> defs yes ++ defs no
      SLoop _ _ _ body -> defs body
      SForEach _ _ body -> defs body
      SWithFirst _ _ _ body fallback -> defs body ++ foldMap defs fallback
      _ -> []
    closure m =
      let m' = Map.map (\ns -> ns <> foldMap (\n -> Map.findWithDefault Set.empty n m) ns) m
      in if m' == m then m else closure m'

-- | What evaluating an expression may read: every name in it, and for
-- each function it calls, what that function reads.
exprReads :: Map String (Set String) -> Expr -> Set String
exprReads funs e = names <> foldMap (\n -> Map.findWithDefault Set.empty n funs) names
  where names = exprNames e

-- | Whether an expression uses an autocolor table, which it may add a
-- point to: that changes how other pixels are colored, so it's kept.
hasAutocolor :: Expr -> Bool
hasAutocolor (Syn _ e) = case e of
  EAutocolor{} -> True
  _ -> any hasAutocolor e

-- | What a loop sets once it's done, besides its own variables.
loopBookkeeping :: Set String
loopBookkeeping = Set.fromList [internalIterations, internalStuck]

-- | A statement, given what's live after it: what's left of it (if
-- anything), and what's live before it.
stmt :: Map String (Set String) -> Set String -> Stmt -> DCE (Maybe Stmt, Set String)
stmt funs live s@(Stmt sr node) = case node of

  SPass -> pure (Nothing, live)

  SSet n e
    | n `Set.member` live || hasAutocolor e ->
        pure (Just s, Set.delete n live <> exprReads funs e)
    | otherwise -> (Nothing, live) <$ removed

  SBlock body -> do
    (body', live') <- block funs live body
    if null body'
      then (Nothing, live') <$ unless (null body) removed
      else pure (Just (Stmt sr (SBlock body')), live')

  -- (by itself, rather than in a block: nothing after it can see it)
  SDecl{} -> block1
  SFun{} -> block1

  SIf c yes no -> do
    (yes', liveYes) <- stmt funs live yes
    (no', liveNo) <- stmt funs live no
    case (yes', no') of
      (Nothing, Nothing) | not (hasAutocolor c) -> (Nothing, live) <$ removed
      _ -> pure ( Just (Stmt sr (SIf c (orPass yes') (orPass no')))
                , liveYes <> liveNo <> exprReads funs c )

  SLoop kind c lim body -> loop c lim body (Stmt sr . SLoop kind c lim)

  SIterate (PVar vsr n) e isWhile c lim ->
    -- (the same as a loop whose body sets the variable)
    loop c lim (Stmt sr (SSet n e)) $ \case
      Stmt _ (SSet _ _) -> Stmt sr (SIterate (PVar vsr n) e isWhile c lim)
      body' -> Stmt sr (SLoop (if isWhile then LoopWhile else LoopUntil) c lim body')

  SForEach item list body -> do
    -- (the item is set anew before each run of the body)
    let base = Set.insert list live
        step x = do
          (_, liveBody) <- stmt funs x body
          pure (base <> Set.delete item liveBody)
    x <- fixpoint step base
    (body', _) <- stmt funs x body
    case body' of
      Nothing -> (Nothing, live) <$ removed
      Just b -> pure (Just (Stmt sr (SForEach item list b)), x)

  SWithFirst item p list body fallback -> do
    (body', liveBody) <- stmt funs live body
    (fallback', liveFallback) <- case fallback of
      Nothing -> pure (Nothing, live)
      Just f -> stmt funs live f
    case (body', fallback') of
      (Nothing, Nothing) | not (hasAutocolor p) -> (Nothing, live) <$ removed
      _ -> do
        when (isJust fallback && isNothing fallback') removed
        pure ( Just (Stmt sr (SWithFirst item p list (orPass body') fallback'))
             , Set.insert list (Set.delete item (liveBody <> exprReads funs p)) <> liveFallback )

  -- Everything else is kept as it is, reading anything it mentions: a
  -- viewer can't draw or change a table, and the rest should have been
  -- expanded already.
  _ -> pure (Just s, live <> stmtNames s)

  where
    orPass = fromMaybe (Stmt sr SPass)

    block1 = do
      (body', live') <- block funs live [s]
      pure (case body' of
              [] -> Nothing
              _ -> Just (Stmt sr (SBlock body')), live')

    -- A loop runs its body any number of times, and then sets its
    -- iteration count and whether it got stuck. What's live at the top
    -- of the loop (before each check of its condition, and after each
    -- run of its body) is what's live after the loop (but for those
    -- two), what its condition and limit read, and what's live before its
    -- body, from there: the least set closed under all that.
    loop c lim body rebuild = do
      let base = (live `Set.difference` loopBookkeeping) <> exprReads funs c <> foldMap (exprReads funs) lim
          step x = do
            (_, liveBody) <- stmt funs x body
            pure (base <> liveBody)
      x <- fixpoint step base
      (body', _) <- stmt funs x body
      let bookkeepingRead = not (Set.null (live `Set.intersection` loopBookkeeping))
          effects = hasAutocolor c || any hasAutocolor lim
      case body' of
        Nothing | not bookkeepingRead && not effects -> (Nothing, live) <$ removed
        _ -> pure (Just (rebuild (fromMaybe (Stmt (stmtRange body) SPass) body')), x)

-- | The statements of a block, given what's live after them. A
-- declaration's scope is the rest of the block, so it's decided by
-- what's left of the rest.
block :: Map String (Set String) -> Set String -> [Stmt] -> DCE ([Stmt], Set String)
block funs live = \case
  [] -> pure ([], live)
  s@(Stmt sr node) : rest -> do
    (rest', liveRest) <- block funs live rest
    let mentioned n = any (Set.member n . stmtNames) rest'
    case node of
      SDecl n mty e
        | n `Set.member` liveRest || hasAutocolor e ->
            pure (s : rest', Set.delete n liveRest <> exprReads funs e)
        | mentioned n, Just ty <- mty, hasZero ty -> do
            -- (assigned again before it's read: its first value is never
            -- used, but it's still the variable's declaration)
            case e of
              Syn _ EZero -> pure ()
              _ -> removed
            pure (Stmt sr (SDecl n (Just ty) (Syn (synRange e) EZero)) : rest', Set.delete n liveRest)
        | mentioned n -> pure (s : rest', Set.delete n liveRest <> exprReads funs e)
        | otherwise -> (rest', liveRest) <$ removed
      SFun f _ _
        | mentioned f -> pure (s : rest', liveRest)
        | otherwise -> (rest', liveRest) <$ removed
      _ -> do
        (s', live') <- stmt funs liveRest s
        pure (maybe rest' (: rest') s', live')

-- | Whether 'EZero' can stand for a value of a type (see
-- 'Language.Value.Typing.zeroOf').
hasZero :: FSType -> Bool
hasZero = \case
  IntegerT -> True
  RealT -> True
  ComplexT -> True
  BooleanT -> True
  ColorT -> True
  TextT -> True
  TupleT ts -> all hasZero ts
  ListT _ -> True
  _ -> False

-- | The least fixed point of a growing function on sets, from a start.
-- (What's live only grows, and there are finitely many names in the code,
-- so this ends.)
fixpoint :: (Set String -> DCE (Set String)) -> Set String -> DCE (Set String)
fixpoint step x = do
  -- (whatever was removed while looking for it doesn't count: only what
  -- the last run, on the fixed point, removes)
  let (x', _) = runWriter (step x)
  if x' == x then pure x else fixpoint step x'
