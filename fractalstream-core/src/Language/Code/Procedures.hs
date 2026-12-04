-- | Shared blocks of code: @define name(x, y):@ followed by a block, run
-- with @run name(a, b)@. Each @run@ is expanded, before inference and
-- elaboration, into a block that declares a fresh variable for each
-- parameter (initialized to the argument, with its type inferred as for
-- @x := e@) followed by the code, with the parameters renamed. So
-- parameters behave like local variables holding the arguments, and other
-- names in the code are resolved, and typechecked, where it is run.
--
-- A definition scopes over the rest of its block, and code can only run
-- the blocks defined before it (so never itself).
--
-- The code shares the variables where it's run: it reads and sets them
-- (`color`, a loop's `z`, configuration values). But the variables it
-- declares itself are its own, renamed for each run as its parameters
-- are: they can have the same names as the caller's, and the caller can't
-- see them after the run.
--
-- A parameter written @&x@ is no copy: it's the caller's variable itself
-- (the argument must be a variable), by another name. So a run means
-- exactly what its code would mean written out in place, with the
-- caller's variable for each @&@ parameter: setting @x@ sets it, and
-- @diff(w, x)@ is by it. (Two @&@ parameters can be given the same
-- variable: then they're the same variable.)
module Language.Code.Procedures
  ( expandRuns
  , renameStmt
  ) where

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Set as Set

import Language.Typecheck
import Language.Parser.SourceRange
import Language.Code.Syntax
import Language.Value.Syntax (Expr, Syn(..), ExprF(EVar))
import Language.Code.Typecheck.Functions (splitArgs, rename, isFunctionArg)
import Language.Code.FunctionArgs (substituteFunctionInStmt)
import Data.List (partition, (\\))

-- | A block of code: its parameters, its body, and the blocks of code that
-- were defined where it was.
data ProcDef = ProcDef [Param] Stmt Procs

type Procs = Map String ProcDef

type Expand = StateT Int TC

-- | Expand every @run@, and drop the definitions.
expandRuns :: Stmt -> TC Stmt
expandRuns s = evalStateT (stmt Map.empty s) 0

stmt :: Procs -> Stmt -> Expand Stmt
stmt procs (Stmt sr node) = Stmt sr <$> case node of
  SBlock body -> SBlock <$> block procs body
  -- a definition only makes sense as part of a block
  SProc{} -> SBlock <$> block procs [Stmt sr node]
  SRun name arg -> run procs sr name arg
  SIf c yes no -> SIf c <$> stmt procs yes <*> stmt procs no
  SLoop kind c lim body -> SLoop kind c lim <$> stmt procs body
  SForEach item list body -> SForEach item list <$> stmt procs body
  SWithFirst item p list body fallback ->
    SWithFirst item p list <$> stmt procs body <*> traverse (stmt procs) fallback
  _ -> pure node

block :: Procs -> [Stmt] -> Expand [Stmt]
block procs = \case
  [] -> pure []
  Stmt sr (SProc name params body) : rest -> do
    when (Map.member name procs) $ throwError (AlreadyDefined sr name)
    block (Map.insert name (ProcDef params body procs) procs) rest
  s : rest -> (:) <$> stmt procs s <*> block procs rest

run :: Procs -> SourceRange -> String -> Maybe Expr -> Expand StmtF
run procs sr name arg = do
  ProcDef params body defProcs <-
    maybe (throwError (MissingCode sr name)) pure (Map.lookup name procs)
  k <- get
  put (k + 1)
  (spread, args) <- case (params, arg) of
    ([], Nothing) -> pure ([], [])
    ([], Just _) -> advise sr (name ++ " takes no arguments.")
    _ -> lift (splitArgs sr name (length params) ("[internal] " ++ name ++ ".tuple #" ++ show k)
                         (maybeToList arg))
  -- (an `&` parameter is the caller's variable: its argument has to be one)
  let (refArgs, copyArgs) = partition (paramByName . fst) (zip params args)
  refs <- forM refArgs $ \(Param p _, a) -> case a of
    Syn _ (EVar v) | not (isFunctionArg a) -> pure (p, v)
    Syn asr _ -> advise (if asr == NoSourceRange then sr else asr)
                        ("The argument for `&" ++ p ++ "` must be a variable.")
  -- (a parameter given a function is put in place, applied, in the code:
  -- see "Language.Code.FunctionArgs")
  let (fnArgs, valArgs) = partition (isFunctionArg . snd) [ (p, a) | (Param p _, a) <- copyArgs ]
      names = [ parameterCopyName name p k | (p, _) <- valArgs ]
      tag = name ++ " #" ++ show k
      -- (an `&` parameter's name, until the code's own variables are
      -- renamed: one that can't be among them, or the caller's)
      held = [ (p, "[internal] " ++ name ++ ".&" ++ p ++ " #" ++ show k) | (p, _) <- refs ]
      callers = Map.fromList [ (h, v) | ((_, h), (_, v)) <- zip held refs ]
  body1 <- lift (foldM (\b (p, a) -> substituteFunctionInStmt tag p a b)
                       (renameStmt (Map.fromList (zip (map fst valArgs) names ++ held)) body) fnArgs)
  body2 <- stmt defProcs body1
  -- Its own variables, renamed for this run, like its parameters: after
  -- the blocks it runs are expanded, since they share its variables too
  -- (a block it runs can set one of them).
  -- (`_`, a part of a tuple that isn't wanted, isn't a variable: see
  -- "Language.Code.Tuples")
  let own = Set.toList (Set.delete "_" (ownDeclarations body)) \\ paramNames params
      ownNames = Map.fromList [ (v, "[internal] " ++ name ++ "." ++ v ++ " #" ++ show k) | v <- own ]
      body' = renameStmt callers (renameStmt ownNames body2)
  pure (SBlock ([ Stmt sr (SDecl n Nothing a) | (n, a) <- spread ]
                ++ [ Stmt sr (SDecl n Nothing a) | (n, (_, a)) <- zip names valArgs ] ++ [body']))

-- | The variables a block of code declares itself (not inside the
-- functions or blocks of code it defines, which are their own scopes).
ownDeclarations :: Stmt -> Set String
ownDeclarations (Stmt _ node) = case node of
  SBlock body -> foldMap ownDeclarations body
  SDecl n _ _ -> Set.singleton n
  SDeclTuple p _ -> Set.fromList (patternNames p)
  SDeclHomogeneous ns _ -> Set.fromList ns
  SIf _ yes no -> ownDeclarations yes <> ownDeclarations no
  SLoop _ _ _ body -> ownDeclarations body
  SForEach item _ body -> Set.insert item (ownDeclarations body)
  SWithFirst item _ _ body fallback -> Set.insert item (ownDeclarations body <> foldMap ownDeclarations fallback)
  _ -> Set.empty

-- | Rename variables, wherever they occur.
renameStmt :: Map String String -> Stmt -> Stmt
renameStmt m (Stmt sr node) = Stmt sr $ case node of
  SBlock body -> SBlock (map go body)
  SDecl n ty e -> SDecl (var n) ty (expr e)
  SSet n e -> SSet (var n) (expr e)
  SDeclTuple p e -> SDeclTuple (pat p) (expr e)
  SSetTuple p e -> SSetTuple (pat p) (expr e)
  SDeclHomogeneous ns e -> SDeclHomogeneous (map var ns) (expr e)
  SFun f params e -> SFun f params (rename (Map.withoutKeys m (Set.fromList (paramNames params))) e)
  SIf c yes no -> SIf (expr c) (go yes) (go no)
  SLoop kind c lim body -> SLoop kind (expr c) (expr <$> lim) (go body)
  SIterate p e isWhile c lim -> SIterate (pat p) (expr e) isWhile (expr c) (expr <$> lim)
  SPass -> SPass
  SSetTable n ix v -> SSetTable (var n) (expr ix) (expr v)
  SResize n sz fill -> SResize (var n) (expr sz) (expr <$> fill)
  SAllocate n sz corners fill -> SAllocate (var n) (expr sz) (bimap expr expr <$> corners) (expr <$> fill)
  SDraw d -> SDraw $ case d of
    DrawPointAt p -> DrawPointAt (expr p)
    DrawCircleAt f c r unit -> DrawCircleAt f (expr c) (expr r) unit
    DrawRectFrom f a b -> DrawRectFrom f (expr a) (expr b)
    DrawLineFrom a b -> DrawLineFrom (expr a) (expr b)
    UseStroke c -> UseStroke (expr c)
    UseFill c -> UseFill (expr c)
    EraseAll -> EraseAll
    WriteAt t p -> WriteAt (expr t) (expr p)
  SForEach item list body -> SForEach (var item) (var list) (go body)
  SWithFirst item p list body fallback ->
    SWithFirst (var item) (expr p) (var list) (go body) (go <$> fallback)
  SProc name params body ->
    SProc name params (renameStmt (Map.withoutKeys m (Set.fromList (paramNames params))) body)
  SFunction name params body ->
    SFunction name params (renameStmt (Map.withoutKeys m (Set.fromList (paramNames params))) body)
  SRun name arg -> SRun name (expr <$> arg)
  where
    go = renameStmt m
    expr = rename m
    var n = Map.findWithDefault n n m
    pat = \case
      PVar r n -> PVar r (var n)
      PTuple r ps -> PTuple r (map pat ps)
