{-# language RecursiveDo, DataKinds, ImpredicativeTypes #-}
module Language.Code.Parser
  ( parseCode
  , parseParsedCode
  , codeBlockGrammar
  , codeStatementsGrammar
  , CommonDefs(..)
  , noCommonDefs
  , stdlibCode
  , parseStdlib
  , viewKindName
  , viewPixelSizeName
  , viewMobiusNames
  -- * Re-exports
  , TCError
  , ParseError
  , ppFullError
  , ParsedCode
  , withDefinedFunctions
  , withCommon
  , withUsedCommon
  , runParsedCode
  , runExpandedCode
  ) where

import FractalStream.Prelude

import Language.Parser hiding (many)
import Language.Typecheck
import Language.Value.Parser
import Language.Parser.SourceRange (SourceRange(..), Pos(..))
import Language.Code
import Language.Parser.Tokenizer
import Language.Code.Syntax
import Language.Draw (RadiusUnit(..))
import Language.Value.Syntax (Syn(..), ExprF(..))
import Language.Code.Typecheck
import Language.Code.Typecheck.Functions (freeVars)
import Language.Code.FunctionBlocks (bodyUses)
import qualified Data.Map as Map

import qualified Data.Set as Set
import Language.Stdlib (stdlibName, stdlibSource, isStdlibCode)
import Language.Code.Procedures (renameStmt)
import Language.Code.Previous (mapStmtRanges, mapStmtExprs)
import Language.Value.Builtins (viewKindName, viewPixelSizeName, viewMobiusNames)

------------------------------------------------------
-- Main function for parsing Code
------------------------------------------------------

-- | What a script's grammar needs to know about the project's shared
-- definitions.
data CommonDefs = CommonDefs
  { funNames     :: Set String
    -- ^ The names of the user-defined functions, which the grammar
    -- parses as function calls rather than as variables.
  , commonCode   :: [Stmt]
    -- ^ Statements (from a project's @\@common@ stanzas) to prepend to
    -- every viewer and tool script; see 'withCommon'.
  , ownNames     :: Set String
    -- ^ The built-in names the script takes for its own (see
    -- 'Language.Parser.ownBuiltinNames'): the project's, from its
    -- @\@config@ and @\@common@ stanzas, and the stanza's own. The
    -- grammar reads them as the script's, not as the built-ins.
  }

-- | No project definitions: only the standard library's (see
-- 'stdlibCode').
noCommonDefs :: CommonDefs
noCommonDefs = CommonDefs Set.empty stdlibCode Set.empty

-- | The standard library's definitions (see "Language.Stdlib"), written as
-- if in a project's @\@common@ (so that, like those, they're only added to
-- the scripts that use them).
stdlibCode :: [Stmt]
stdlibCode = parseStdlib stdlibSource

-- | Parse a standard library's source: function definitions, @f(x) := ...@
-- or @function f(x):@ with a body, and blocks of code, @define f(x):@,
-- under the names no script can write ('stdlibName').
--
-- A standard library block of code uses only its parameters, its own
-- variables, the standard library's definitions, and the built-in values
-- every script has: never a variable of the code that runs it, by its
-- name (what that code calls its variables is up to it). It's given those
-- as @&@ parameters instead.
--
-- The standard library is parsed as no script's own: so where it uses one
-- of its own names, it means its own definition. Its @internal_@ names are
-- the values no script can name
-- ('Language.Value.Parser.stdlibInternalNames'). Its definitions have no
-- source ranges (which would point into the standard library's source,
-- not the script's): so where a script calls one, anything said about its
-- body is said about the call.
parseStdlib :: String -> [Stmt]
parseStdlib src =
  case parse (codeBlockGrammar (CommonDefs Set.empty [] Set.empty)) (tokenizeWithIndentation src) of
    Left err -> error ("internal error: the standard library doesn't parse: " ++ ppFullError err src)
    Right (Stmt _ (SBlock stmts)) -> map define stmts
    Right stmt -> [define stmt]
  where
    define (Stmt _ def) = mapStmtRanges (const NoSourceRange) . renameStmt internals . Stmt NoSourceRange $
      case def of
        SFun f params e -> SFun (stdlibName f) params e
        SFunction f params body ->
          SFunction (stdlibName f) params
            (renameStmt (Map.singleton (functionValueName f) (functionValueName (stdlibName f))) body)
        SProc f params body -> case callerNames params body of
          [] -> SProc (stdlibName f) params body
          ns -> error ("internal error: the standard library's `" ++ f ++ "` uses the caller's "
                       ++ intercalate ", " ns ++ ": give it to the block as an `&` parameter")
        other -> error ("internal error: the standard library may only define functions and blocks of code: " ++ show other)
    internals = Map.fromList stdlibInternalNames

-- | The variables a block of code uses that aren't its parameters, its own,
-- the standard library's, or built-in values (see 'parseStdlib').
callerNames :: [Param] -> Stmt -> [String]
callerNames params body = Set.toList (Set.filter (not . allowed) used)
  where
    stmts = subStmts body
    used = Set.fromList (concatMap (Map.keys . freeVars) exprs) <> Set.fromList (concatMap targets stmts)
    exprs = execState (mapStmtExprs (\e -> modify (e :) $> e) body) []
    declared = Set.fromList (paramNames params) <> foldMap (Set.fromList . definedNames) stmts
               <> Set.fromList (concatMap bound stmts)
    allowed n = Set.member n declared || "[" `isPrefixOf` n || n `elem` builtinValues
                || any (\(a, b) -> n == a || n == b) stdlibInternalNames
    builtinValues = ["_", "max_iters", "escape_radius", "vanishing_radius", "pixel_size"]
    targets (Stmt _ sn) = case sn of
      SSet n _ -> [n]
      SSetTuple p _ -> patternNames p
      SSetTable n _ _ -> [n]
      SResize n _ _ -> [n]
      SAllocate n _ _ _ -> [n]
      SForEach _ list _ -> [list]
      SWithFirst _ _ list _ _ -> [list]
      SIterate p _ _ _ _ -> patternNames p
      _ -> []
    bound (Stmt _ sn) = case sn of
      SForEach item _ _ -> [item]
      SWithFirst item _ _ _ _ -> [item]
      _ -> []
    subStmts s@(Stmt _ sn) = s : case sn of
      SBlock ss -> concatMap subStmts ss
      SIf _ a b -> subStmts a ++ subStmts b
      SLoop _ _ _ b -> subStmts b
      SForEach _ _ b -> subStmts b
      SWithFirst _ _ _ b fb -> subStmts b ++ foldMap subStmts fb
      SProc _ _ b -> subStmts b
      SFunction _ _ b -> subStmts b
      _ -> []

-- | Prepend the common statements that a script body uses (directly, or
-- through other common definitions) to it, so that their declarations
-- and function definitions scope over the whole body. Unused definitions
-- are left out, so a definition that mentions a variable some scripts
-- don't have (like a viewer's coordinate, which tool refresh handlers
-- don't see) only matters where it is used.
withCommon :: CommonDefs -> ParsedCode -> ParsedCode
withCommon defs = withUsedCommon defs . stanzaFunctionScopes

-- | Prepend the common statements that the code uses, as 'withCommon'
-- does, without its checks of the code's own functions.
withUsedCommon :: CommonDefs -> ParsedCode -> ParsedCode
withUsedCommon CommonDefs{commonCode} body = case (used, body) of
  ([], _) -> body
  (_, Stmt sr (SBlock stmts)) -> Stmt sr (SBlock (used ++ stmts))
  _ -> Stmt (stmtRange body) (SBlock (used ++ [body]))
  where
    -- Walk the common statements backwards, keeping each one that
    -- defines something needed later (by the body, or by a kept
    -- definition after it).
    used = fst (foldr keep ([], stmtNames body) commonCode)
    keep stmt (kept, needed)
      | any (`Set.member` needed) (definedNames stmt) = (stmt : kept, needed <> stmtNames stmt)
      | otherwise = (kept, needed)

-- | A function that a stanza's own code defines (not @\@common@'s) can't
-- use the variables that code declares before it: a function sees its
-- parameters, its own variables, and the project's names (from
-- @\@config@ and @\@common@, and the viewer's or tool's variables, and the
-- built-in ones). One that does is reported, by a statement after it
-- that fails to typecheck with the explanation (whether or not the
-- function is ever called).
stanzaFunctionScopes :: ParsedCode -> ParsedCode
stanzaFunctionScopes = go Set.empty
  where
    go declared (Stmt sr stmtNode) = Stmt sr $ case stmtNode of
      SBlock body -> SBlock (block declared body)
      SIf c yes no -> SIf c (go declared yes) (go declared no)
      SLoop kind c lim body -> SLoop kind c lim (go declared body)
      SForEach item list body -> SForEach item list (go (Set.insert item declared) body)
      SWithFirst item p list body fallback ->
        SWithFirst item p list (go (Set.insert item declared) body) (go declared <$> fallback)
      SProc name params body -> SProc name params (go (declared <> Set.fromList (paramNames params)) body)
      other -> other

    block declared = \case
      [] -> []
      s@(Stmt _ sNode) : rest ->
        let uses = case sNode of
              SFun f params e -> (f,) <$> Map.toList (freeVars e `Map.withoutKeys` Set.fromList params)
              SFunction f params b -> (f,) <$> Map.toList (bodyUses f params b)
              _ -> []
            here = case [ (f, n, usr) | (f, (n, usr)) <- uses, Set.member n declared ] of
              (f, n, usr) : _ -> [scopeError f n usr]
              [] -> []
            declared' = declared <> Set.fromList (case sNode of
              SDecl n _ _ -> [n]
              SDeclTuple p _ -> patternNames p
              SDeclHomogeneous ns _ -> ns
              _ -> [])
        in go declared s : here ++ block declared' rest

    scopeError f n usr = Stmt usr (SDecl "[internal] function scope" Nothing (Syn usr (EAdvice
      ("`" ++ n ++ "` is a variable of this " ++ "stanza's own code, so the function `" ++ f
       ++ "` can't use it: a function sees only its parameters, its own variables, and the \
          \project's names (from @config and @common, and the viewer's or tool's variables)."))))

-- | Record the names of the functions defined (by @f(...) := ...@)
-- anywhere in the given tokens, so that the grammar can parse calls to
-- them, and the built-in names they take for the script's own.
withDefinedFunctions :: [SRToken] -> CommonDefs -> CommonDefs
withDefinedFunctions toks defs =
  defs { funNames = funNames defs `Set.union` Set.fromList (definedFunctionNames (map baseToken toks))
       , ownNames = ownNames defs `Set.union` ownBuiltinNames toks }

-- | Parse and typecheck code, with the common definitions it uses (see
-- 'withUsedCommon'), such as the standard library's.
parseCode :: forall env
           . EnvironmentProxy env
          -> CommonDefs
          -> String
          -> Either (Either ParseError TCError) (Code env)
parseCode env defs input = do
  c <- parseParsedCode defs input
  first Right (runParsedCode env (withUsedCommon defs c))

-- | Parse code, without the common definitions it uses (see 'withCommon').

parseParsedCode :: CommonDefs -> String -> Either (Either ParseError TCError) ParsedCode
parseParsedCode defs input =
  let toks = tokenizeWithIndentation input
  in first Left (parse (codeBlockGrammar (withDefinedFunctions toks defs)) toks)

------------------------------------------------------
-- Code grammar
------------------------------------------------------

-- | The grammar for a single indented block of statements (what follows a
-- header line like @if ...:@, @until ...:@, or, for whole-program/handler-
-- body parsing, the entire input). Exported so that other grammars with
-- their own header syntax (e.g. 'Actor.Event's tool-script grammar) can
-- recurse into statement-block parsing from their own 'Grammar' computation,
-- the same way this grammar itself calls into 'valueGrammar'.
codeBlockGrammar :: forall r
                  . CommonDefs
                 -> Grammar r (Prod r ParsedCode)
codeBlockGrammar defs = do
  statements <- codeStatementsGrammar defs
  rule ((token Indent *> statements <* token Dedent) <?> "indented statements")

-- | The grammar for a bare sequence of statements with no surrounding
-- @Indent@\/@Dedent@ tokens -- i.e. the part of 'codeBlockGrammar' that
-- comes after its own @Indent@ is consumed and before its @Dedent@.
-- Exported so that a grammar whose statement sequences aren't indentation-
-- delimited (e.g. a future unified project-script grammar, where a
-- @\@viewer@\/@\@tool@ stanza's body sits flush with its own header rather
-- than nested beneath it) can still reuse the full statement-level
-- language -- declarations, assignments, function definitions, loops,
-- conditionals, and draw commands -- without re-deriving any of it.
codeStatementsGrammar :: forall r
                        . CommonDefs
                       -> Grammar r (Prod r ParsedCode)
codeStatementsGrammar CommonDefs{..} = mdo

  let codeName n | isStdlibCode n, not (Set.member n ownNames) = stdlibName n
                 | otherwise = n

  toplevel <- ruleChoice
    [ block
    , lineStatement
    ]

  statements <- rule (node (SBlock <$> many toplevel) <?> "statements")

  block <- rule ((token Indent *> statements <* token Dedent) <?> "indented statements")

  typ <- typeGrammar

  lineStatement <- ruleChoice
    [ simpleStatement <* nl
    , node
      (SDecl <$> ident
             <*> (Just <$> (colon *> typ))
             <*> (token ColonEquals *> value <* nl)) <?> "variable initialization"
    , node
      (SDecl <$> ident
             <*> pure Nothing
             <*> (token ColonEquals *> value <* nl)) <?> "variable initialization"
    , node
      (SDeclTuple <$> tupleTargets
                  <*> (token ColonEquals *> value <* nl)) <?> "variable initialization"
    -- `[a : b] := p`: homogeneous coordinates of a point of ℙ¹ or Ĉ
    , node
      (SDeclHomogeneous <$> (token OpenBracket *> ((:) <$> ident <*> some (token Colon *> ident)) <* token CloseBracket)
                        <*> (token ColonEquals *> value <* nl)) <?> "homogeneous coordinates"
    , node
      (SProc <$> (lit "define" *> ident)
             <*> (fromMaybe [] <$> optional procParams)
             <*> (colon *> nl *> block)) <?> "code definition"
    , node
      (SFunction <$> (lit "function" *> ident)
                 <*> functionParams
                 <*> (colon *> nl *> block)) <?> "function definition"
    , node
      -- (a standard library block of code, unless the script defines that
      -- name itself, is the standard library's: see "Language.Stdlib")
      (SRun <$> (lit "run" *> (codeName <$> ident))
            <*> (optional value <* nl)) <?> "run"
    , node
      (SFun <$> ident
            <*> argList
            <*> (token ColonEquals *> value <* nl)) <?> "function definition"
    , node
      (SIf <$> (token If *> value <* (colon <* nl))
           <*> block
           <*> elseIf) <?> "if statement"
    , node
      ((\c l b -> SLoop LoopWhile c l b)
        <$> (lit "while" *> value)
        <*> (optional upTo <* colon <* nl)
        <*> block) <?> "while loop"
    , node
      ((\l b c -> SLoop LoopDoWhile c l b)
        <$> (lit "repeat" *> optional upTo <* colon <* nl)
        <*> block
        <*> (lit "while" *> value <* nl)) <?> "repeat...while loop"
    , node
      ((\c l b -> SLoop LoopUntil c l b)
        <$> (lit "until" *> value)
        <*> (optional upTo <* colon <* nl)
        <*> block) <?> "until loop"
    , node
      ((\l b c -> SLoop LoopDoUntil c l b)
        <$> (lit "repeat" *> optional upTo <* colon <* nl)
        <*> block
        <*> (lit "until" *> value <* nl)) <?> "repeat...until loop"
    , node
      ((\l b -> SLoop LoopWhile true (Just l) b)
       <$> (lit "repeat" *> value <* token TimesKeyword <* colon <* nl)
       <*> block)
    , effect <?> "extended operation"
    ]

  argList <- rule $
    ((:) <$> (token OpenParen *> ident)
         <*> ((many (token Comma *> ident)) <* token CloseParen))
  -- (a `define`'s parameters: `&x` is the caller's variable itself)
  procParam <- rule $
    (\byName n -> Param n (isJust byName)) <$> optional (token Ampersand) <*> ident
  procParams <- rule $
    ((:) <$> (token OpenParen *> procParam)
         <*> ((many (token Comma *> procParam)) <* token CloseParen))
  -- (a function with a body can have none, `function current():`, for a
  -- value it takes some statements to work out; a one-line one can't,
  -- since that's just a value, `x := e`)
  functionParams <- ruleChoice
    [ argList
    , [] <$ (token OpenParen *> token CloseParen)
    ]

  upTo <- rule (lit "up" *> token ToKeyword *> value <* token TimesKeyword)

  -- What a tuple assignment assigns to: a variable, or two or more
  -- patterns in parentheses (a tuple's parts).
  patternAtom <- rule $
        withSourceRange ((\n sr -> PVar sr n) <$> ident)
    <|> (token OpenParen *> patternTuple <* token CloseParen)
  patternTuple <- rule $
    withSourceRange ((\p ps sr -> PTuple sr (p : ps))
                       <$> patternAtom <*> some (token Comma *> patternAtom))
  -- a tuple of targets, with or without its parentheses:
  -- `x, y <- ...` or `(x, y) <- ...`
  tupleTargets <- rule $
    patternTuple <|> (token OpenParen *> patternTuple <* token CloseParen)
  -- `iterate z -> ...` or `iterate (x, y) -> ...`
  iterateTarget <- rule $
        withSourceRange ((\n sr -> PVar sr n) <$> ident)
    <|> (token OpenParen *> patternTuple <* token CloseParen)

  elseIf <- ruleChoice
    [ ((token Else *> colon *> nl) *> block) <?> "else clause"
    , node
      (SIf <$> ((token Else *> token If) *> value <* (colon <* nl))
           <*> block
           <*> elseIf) <?> "else if clause"
    , pure (Stmt NoSourceRange SPass) <?> "end of block"
    ]

  let lit = token . Identifier

  simpleStatement <- ruleChoice
    [ node
      (SSet <$> ident <*> (token LeftArrow *> value)) <?> "variable assignment"
    , node
      (SSetTuple <$> tupleTargets <*> (token LeftArrow *> value)) <?> "variable assignment"
    , node
      (SIterate
        <$> (lit "iterate" *> iterateTarget <* token RightArrow)
        <*> value
        <*> ((lit "while" $> True) <|> (lit "until" $> False))
        <*> value
        <*> optional upTo)
    , node
      ( (\v e n -> SIterate v e True true (Just n))
       <$> (lit "iterate" *> iterateTarget <* token RightArrow)
       <*> value
       <*> (lit "for" *> value <* token TimesKeyword))
    , node (SPass <$ lit "pass") <?> "pass"
    -- writing a table's cell: `T @ (j, k) <- v`, or `T @ point z <- v`,
    -- or a slice of it: `T @ (j, *) <- xs`, `T @ * <- xs`
    , node
      (SSetTable <$> ident <*> (token At *> value) <*> (token LeftArrow *> value))
      <?> "table assignment"
    -- `resize T to (w, h)`, maybe `filled with v`
    , node
      (SResize <$> (lit "resize" *> ident)
               <*> (token ToKeyword *> tableSize)
               <*> optional (lit "filled" *> lit "with" *> value))
      <?> "table resize"
    -- `reset T to (w, h)`, maybe `from p to q`, maybe `filled with v`
    , node
      (SAllocate <$> (lit "reset" *> ident)
                 <*> (token ToKeyword *> tableSize)
                 <*> optional ((,) <$> (lit "from" *> value) <*> (token ToKeyword *> beforeWords))
                 <*> optional (lit "filled" *> lit "with" *> value))
      <?> "table reset"
    ]

  let true = Syn NoSourceRange (ELit "`true`" (SomeHaskellType BooleanType True))

  value <- valueGrammarWithFunctions funNames ownNames
  -- (a value a statement's own word can follow, `4 pixels` or `q filled
  -- with`: there the word is the statement's, even if the script has a
  -- variable of that name, which would make `4 pixels` a product)
  beforeWords <- valueGrammarWithFunctions funNames (ownNames `Set.difference` Set.fromList ["pixels", "filled"])

  -- A table's size, in `allocate`: in parentheses, or a single name or
  -- number, so that what follows (`from p to q`) can't be read as part
  -- of it (`(w, h) from p` would be an implicit product).
  tableSize <- ruleChoice
    [ token OpenParen *> value <* token CloseParen
    , withSourceRange ((\n sr -> Syn sr (EVar n)) <$> ident)
    , withSourceRange ((\n sr -> Syn sr (ELit (show n) (SomeHaskellType IntegerType (fromInteger n))))
                       <$> tokenMatch (\case { NumberI n -> Just n; _ -> Nothing }))
    ]

  effect <- ruleChoice
    [ toplevelDrawCommand
    , listCommand
    ]

  toplevelDrawCommand <- ruleChoice
    [ (tok "draw" *> drawCommand <* nl)
    , (tok "use" *> penCommand <* nl)
    , (tok "erase" *> eraseCommand <* nl)
    , (tok "write" *> writeCommand <* nl)
    ]

  eraseCommand <- ruleChoice [draw (pure EraseAll)]

  drawCommand <- ruleChoice
    [ draw
      (DrawPointAt <$> ((tok "point" *> tok "at") *> value))
    , draw
      (DrawCircleAt <$> (isJust <$> optional (tok "filled"))
                    <*> ((tok "circle" *> tok "at") *> value)
                    <*> ((tok "with" *> tok "radius") *> beforeWords)
                    <*> (maybe ModelUnits (const ScreenPixels) <$> optional (tok "pixels")))
    , draw
      (DrawRectFrom <$> (isJust <$> optional (tok "filled"))
                    <*> ((tok "rectangle" *> tok "from") *> value)
                    <*> (token ToKeyword *> value))
    , draw
      (DrawLineFrom <$> ((tok "line" *> tok "from") *> value)
                    <*> (token ToKeyword *> value))
    ]

  strokeOrLine <- ruleChoice
    [ tok "stroke", tok "line" ]

  penCommand <- ruleChoice
    [ draw (UseFill   <$> (value <* (tok "for" *> tok "fill")))
    , draw (UseStroke <$> (value <* (tok "for" *> strokeOrLine)))
    ]

  writeCommand <- rule $
    draw (WriteAt <$> value <*> (tok "at" *> value))

  listCommand <- ruleChoice
    [ withSourceRange
      ((\item list body sr -> withListVar sr list (\l -> SForEach item l body))
      <$> (tok "for" *> tok "each" *> ident)
      <*> (tok "in" *> value)
      <*> (colon *> nl *> block))
    -- `for each (a, b) in list:`, each item taken apart: a hidden item,
    -- and `(a, b) := item` first thing in the body (which is how
    -- "Language.Code.Previous" knows `previous a` is the item's)
    , withSourceRange
      ((\pat list body sr ->
          let item = forEachItem sr
          in withListVar sr list (\l -> SForEach item l
               (Stmt sr (SBlock [ Stmt sr (SDeclTuple pat (Syn sr (EVar item))), body ]))))
      <$> (tok "for" *> tok "each" *> tupleTargets)
      <*> (tok "in" *> value)
      <*> (colon *> nl *> block))
    , withSourceRange
      ((\item p list body fallback sr ->
          withListVar sr list (\l -> SWithFirst item p l body fallback))
      <$> (tok "with" *> tok "first" *> ident)
      <*> (tok "matching" *> value)
      <*> (tok "in" *> value)
      <*> (colon *> nl *> block)
      <*> optional (token Else *> colon *> nl *> block))
    ]

  colon <- rule (token Colon <?> ":")
  nl <- rule (token Newline <?> "end of line")

  pure statements

-- | Build a statement that loops over a list, which the typed AST needs to
-- be a variable. Any other list expression is first stored in a hidden
-- variable, named after the statement's position so that nested loops get
-- different names, and scoped to a block around the statement.
withListVar :: SourceRange -> ParsedValue -> (String -> StmtF) -> ParsedCode
withListVar sr list mk = case list of
  Syn _ (EVar v) -> Stmt sr (mk v)
  _ -> Stmt sr (SBlock [ Stmt sr (SDecl hidden Nothing list), Stmt sr (mk hidden) ])
  where
    hidden = case sr of
      SourceRange (Pos r c) _ -> "[list at " ++ show r ++ ":" ++ show c ++ "]"
      NoSourceRange -> "[list]"

-- | The hidden item of a `for each` whose items are taken apart.
forEachItem :: SourceRange -> String
forEachItem = \case
  SourceRange (Pos r c) _ -> "[item at " ++ show r ++ ":" ++ show c ++ "]"
  NoSourceRange -> "[item]"

node :: Prod r StmtF -> Prod r ParsedCode
node = withSourceRange . fmap (flip Stmt)

draw :: Prod r DrawStmt -> Prod r ParsedCode
draw = node . fmap SDraw

