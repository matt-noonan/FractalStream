{-# language RecursiveDo, OverloadedStrings #-}
-- | Layer 2 of the unified project-script format: a grammar for a whole
-- project file written as a single script with @\@config@\/@\@common@\/
-- @\@viewer@\/@\@tool@ stanzas, e.g.
--
-- > @viewer "Mandelbrot Set" over C size=500x500
-- > z : C := 0
-- > iterate z -> z^2 + C until z escapes
-- >
-- > @config "Configuration"
-- > maxIters : Z := 100  as "Iteration limit:"
--
-- This module only turns script text into a list of 'ParsedStanza's -- it
-- does not yet resolve cross-stanza references (a tool's @for@ attribute,
-- a viewer's @limit=@\/@escape=@\/@vanish=@ attributes naming a config
-- variable) or build any 'Actor.Ensemble.Ensemble'\/'Actor.Viewer.Viewer'\/
-- 'Actor.Tool.Tool' values; that cross-stanza resolution is a later layer.
--
-- Follows the same "one tokenization, one Earley grammar, reuse the
-- existing statement-level grammars" discipline as 'Actor.Event's tool-
-- script grammar: the whole file is tokenized once via
-- 'tokenizeWithIndentation', and each stanza's body reuses
-- 'codeStatementsGrammar' (for @\@viewer@) or 'toolBlocksGrammar' (for
-- @\@tool@) directly, rather than re-tokenizing an extracted substring.
module Actor.Script
  ( ConfigStmt(..)
  , ColorizerParam(..)
  , ColorizerSetting(..)
  , ParsedStanza(..)
  , overlayDrawLayer
  , parseScript
  , scriptCommonDefs
  , implicitBookkeepingStanza
  , withImplicitSettings
  , scriptGrammar
  ) where

import FractalStream.Prelude

import Language.Type
import Language.Parser
import Language.Parser.Tokenizer
import Language.Parser.SourceRange
import Language.Value.Parser
import Language.Code.Parser (CommonDefs(..), noCommonDefs, codeStatementsGrammar, codeBlockGrammar, ParsedCode, withDefinedFunctions, withCommon)
import Language.Code.Syntax (Stmt(..), StmtF(..))
import Actor.Event (toolBlocksGrammar, ParsedToolBlock, toolBlockEvent, Coordinate(..), ViewKind(..))
import Actor.Layout (AppWidget(..))

import qualified Data.Map as Map
import qualified Data.Set as Set
import Text.Read (readMaybe)
import Data.Char (isDigit)
import Data.List (stripPrefix, nub, nubBy, (\\))
import Data.Function (on)
import Numeric (showFFloat)

------------------------------------------------------------
-- Parsed stanza bodies
------------------------------------------------------------

-- | One statement inside an @\@config@ stanza's body (or at the top of a
-- @\@tool@ stanza): either a variable declaration (which becomes a config
-- field in the UI), a line of explanatory text, a plain button, or a row
-- or tabs of these.
data ConfigStmt
  = ConfigDecl
      { cdRange   :: SourceRange
      , cdName    :: String
      , cdType    :: SomeType
      , cdDefault :: ParsedValue
      , cdDefaultRange :: SourceRange
        -- ^ The span of just the @<- value@ expression, not the whole
        -- declaration (which 'cdRange' already covers). Only used
        -- transiently, to fill in 'cdDefaultSrc' below -- see
        -- 'fillDefaultSrcs'.
      , cdDefaultSrc :: String
        -- ^ The raw text of the @<- value@ expression, exactly as the
        -- user wrote it -- empty until 'parseScript's own
        -- 'fillDefaultSrcs' post-processing pass fills it in (the
        -- grammar itself has no access to the original string, only
        -- to already-tokenized input). Lets a caller display\/re-edit
        -- the field's own text, unlike 'cdDefault', which is
        -- already-parsed and no longer textual.
      , cdLabel   :: Maybe String
        -- ^ Overrides the default label (the variable name) when present.
      , cdChoices :: Maybe [String]
        -- ^ When present, this declaration is shown as a dropdown with
        -- these choices; only valid when 'cdType' is @ℤ@, in which case
        -- the variable's value is the chosen index.
      , cdPoint :: Maybe FSType
        -- ^ For a type with points of the sphere in it, Ĉ or ℙ¹ (a point,
        -- a list of them, ...): the type as the script has it ('cdType'
        -- has each point as a pair of complex numbers, its homogeneous
        -- coordinates; see "Language.Code.Projective").
      }
  | ConfigTable SourceRange String SomeType
    -- ^ @T : Table 2 of C@: a table, with no default (it starts out
    -- empty) and no field in the panel; tools fill it in.
  | ConfigText String
  | ConfigButton SourceRange String String (Maybe String)
    -- ^ A button, with its shortcut key (@""@ without one), and its
    -- @enabled if@ condition, if it has one; only meaningful in a
    -- @\@tool@ or an @\@overlay@, whose @on button@ handlers it
    -- triggers (a @\@config@ stanza rejects it). Only an overlay's
    -- buttons have shortcuts.
  | ConfigWidget AppWidget
    -- ^ Something the app draws and runs itself (no script can write
    -- one: the "Color settings" page has them)
  | ConfigRow [ConfigStmt]
    -- ^ An indented @row:@ block; its statements are laid out side by
    -- side instead of stacked vertically.
  | ConfigTabs [(String, [ConfigStmt])]
    -- ^ A run of consecutive @tab "Label":@ blocks, shown as one group
    -- of tabs with one page per block.

-- | Collect a block's parsed statements, merging each run of consecutive
-- @tab@ blocks into a single tab group.
configStmts :: [Either e ConfigStmt] -> Either e [ConfigStmt]
configStmts = fmap mergeTabs . sequence
  where
    mergeTabs = \case
      ConfigTabs xs : ConfigTabs ys : rest -> mergeTabs (ConfigTabs (xs ++ ys) : rest)
      stmt : rest -> stmt : mergeTabs rest
      [] -> []

-- | Reject buttons in a @\@config@ stanza: only a tool's @on button@
-- handlers respond to buttons, and only to the tool's own.
noButtons :: [ConfigStmt] -> Either (SourceRange, String) [ConfigStmt]
noButtons stmts = stmts <$ mapM_ check stmts
  where
    check = \case
      ConfigButton sr _ _ _ -> Left (sr, "Buttons can only be created in `@tool` and `@overlay` stanzas.")
      ConfigRow xs  -> mapM_ check xs
      ConfigTabs ts -> mapM_ (mapM_ check . snd) ts
      _ -> pure ()

-- | One stanza of a unified project script, with its body already parsed
-- but not yet resolved against any other stanza.
data ParsedStanza
  = ConfigStanza
      { csTitle :: String
      , csBody  :: [ConfigStmt]
      }
  | ViewerStanza
      { vsTitle       :: String
      , vsCoord       :: Coordinate
        -- ^ The viewer's coordinate: one complex variable (@over@), or a
        -- pair of real ones (@xvar=@ and @yvar=@).
      , vsCenter      :: Maybe String
      , vsPixelSize   :: Maybe String
      , vsAspect      :: Maybe String
      , vsView        :: ViewKind
        -- ^ The @view=@ attribute: how the viewer starts out showing its
        -- points, on the plane (the default) or on the Riemann sphere.
      , vsGroup       :: Maybe String
        -- ^ The @modulo the group@ attribute of a viewer of the hyperbolic plane:
        -- a table of side pairings, or a built-in group (see
        -- "Actor.Viewer.Group").
      , vsGroupCenter :: Maybe String
        -- ^ The @centered at@ attribute: the center of its fundamental
        -- polygon, as written.
        -- ^ The @aspect=@ attribute (a real viewer's pixel height over
        -- its pixel width), as written.
      , vsIterLimit   :: Maybe String
      , vsEscape      :: Maybe String
      , vsVanish      :: Maybe String
        -- ^ Each of these, when present, is a raw expression source
        -- string (not yet parsed\/resolved), exactly mirroring how
        -- 'Actor.Viewer.Complex.ComplexViewer's YAML codec defers parsing
        -- its own @escape-radius@\/@vanishing-radius@\/@iteration-limit@
        -- fields.
      , vsPixelVar    :: Maybe String
        -- ^ The name of a variable to bind to the per-pixel step size, if
        -- given (mirrors the classic YAML's @pixel-size:@ key).
      , vsColorizer   :: Maybe String
        -- ^ The @colorizer=@ attribute, if given: the colorizer this
        -- viewer uses by default (see "Actor.Colorizer"), as written,
        -- e.g. @Rainbow@ or @Smooth(z)@.
      , vsShowIf      :: Maybe String
      , vsLattice     :: Maybe String
        -- ^ The `modulo the lattice` attribute, if given: the periods of a lattice
        -- the viewer's points are folded by (see "Actor.Viewer.Lattice").
      , vsLatticeCenter :: Maybe String
        -- ^ The @centered at@ attribute: its parallelogram's center.
      , vsTiled       :: Maybe String
        -- ^ The @tiled:@ attribute: whether a viewer with a lattice or a
        -- group starts out showing all of its tiles (@true@, the default)
        -- or only its fundamental domain (@false@).
        -- ^ The @show if:@ attribute, if given: a truth value, over the
        -- configuration, for whether the viewer is shown, as written.
      , vsColoring    :: [ColorizerSetting]
        -- ^ The settings of an optional @coloring:@ block: values for its
        -- default colorizer's settings, in place of the colorizer's own
        -- defaults.
      , vsCode        :: ParsedCode
      , vsFunctions   :: Set String
        -- ^ The user-defined functions in scope at the end of the
        -- viewer's code, which is where its colorizer's arguments are
        -- read.
      , vsCommon      :: CommonDefs
        -- ^ The project's @\@common@ definitions (and the standard
        -- library's), for its @show if:@, which is outside its code.
      }
  | CommonStanza
      { cmBody :: ParsedCode
        -- ^ Declarations and function definitions to prepend to every
        -- viewer and tool script (see 'Language.Code.Parser.withCommon').
      }
  | ColorizerStanza
      { czName        :: String
      , czDescription :: Maybe String
      , czConfig      :: [ConfigStmt]
        -- ^ Declarations at the top of the stanza, before its code: each
        -- viewer using this colorizer gets a copy of these fields.
      , czParams      :: [ColorizerParam]
      , czCommon      :: [Stmt]
        -- ^ The @\@common@ statements its code uses (see
        -- 'Language.Code.Parser.withCommon'), to be added along with it
        -- to a viewer that doesn't already have them.
      , czCode        :: ParsedCode
        -- ^ The body of its @define colorize(...):@ block.
      }
  | ToolStanza
      { tsName     :: String
      , tsFor      :: Maybe String
        -- ^ The title of the viewer this tool attaches to, if given.
      , tsShortcut :: String
      , tsIcon     :: Maybe String
      , tsDrawLayer          :: Int
      , tsRefreshOnActivate  :: Bool
      , tsRefreshCanUpdate   :: Bool
      , tsOverlay  :: Bool
        -- ^ Whether this is a viewer's overlay (@\@overlay@): not a
        -- tool anyone selects, but drawings always shown over the viewer,
        -- below every tool's, redrawn by its @on refresh:@ block whenever
        -- the view or the configuration changes.
      , tsConfig   :: [ConfigStmt]
        -- ^ Declarations at the top of the stanza, before any @on ...:@
        -- block, become this tool's own configuration panel -- the same
        -- way a @\@config@ stanza's declarations do.
      , tsBlocks   :: [ParsedToolBlock]
      }

-- | One line of a viewer's @coloring:@ block: @name <- value@.
data ColorizerSetting = ColorizerSetting
  { czsRange      :: SourceRange
  , czsName       :: String
  , czsValue      :: ParsedValue
  , czsValueRange :: SourceRange
  , czsValueSrc   :: String
    -- ^ The value's text, as written (filled in like 'cdDefaultSrc').
  }

-- | One of a colorizer's parameters: @t@, or @t = expression@.
data ColorizerParam = ColorizerParam
  { cpName         :: String
  , cpDefault      :: Maybe ParsedValue
    -- ^ Its default value, used when it isn't given an argument;
    -- without one, it gets the viewer's variable of the same name.
  , cpDefaultRange :: SourceRange
  , cpDefaultSrc   :: String
    -- ^ The default value's text, as written (filled in like
    -- 'cdDefaultSrc').
  }

------------------------------------------------------------
-- Entry point
------------------------------------------------------------

-- | Parse a whole unified project script into its stanzas. Does not
-- resolve cross-stanza references (a tool's @for@, a viewer's
-- @limit=@\/@escape=@\/@vanish=@); see the module header.
--
-- @\@common@ stanzas are parsed first, since their statements (and the
-- names of the functions they define) have to be known to parse the other
-- stanzas' scripts. This has to be two separate 'parse' calls, not one
-- 'mdo'-tied-together grammar: whether an identifier is a function name
-- is a *recognition*-time question for Earley (it needs a yes\/no answer
-- to build its chart), so it can't depend on the very parse result it's
-- deciding inside of.
parseScript :: String -> Either (SourceRange, String) [ParsedStanza]
parseScript input = do
  let chunks = zip [(0 :: Int) ..] (splitStanzas (tokenizeWithIndentation input))
      restChunks = [ ic | ic@(_, c) <- chunks, not (isChunk "common" c) ]
  (commonResults, defs) <- parseCommonChunks input chunks
  restResults <- traverse (\(i, c) -> (i,) <$> parseChunk input defs c) restChunks
  pure (fillDefaultSrcs input (map snd (sortOn fst (commonResults ++ restResults))))

-- | What a project script's @\@common@ stanzas give every other piece of
-- its code: their statements, and the names of the functions they define.
-- For code that isn't part of the script itself but should see the same
-- definitions, such as a movie's script ("Actor.Movie").
scriptCommonDefs :: String -> Either (SourceRange, String) CommonDefs
scriptCommonDefs input =
  snd <$> parseCommonChunks input (zip [0 ..] (splitStanzas (tokenizeWithIndentation input)))

-- | Parse the @\@common@ stanzas among a script's (numbered) stanzas,
-- giving them and the definitions they make.
parseCommonChunks :: String -> [(Int, [SRToken])]
                  -> Either (SourceRange, String) ([(Int, ParsedStanza)], CommonDefs)
parseCommonChunks input chunks = do
  let commonChunks = [ ic | ic@(_, c) <- chunks, isChunk "common" c ]
      -- every stanza can call the functions defined in any @common stanza,
      -- and the names that the @config and @common stanzas take from the
      -- built-ins are the script's everywhere
      configChunks = [ c | (_, c) <- chunks, isChunk "config" c ]
      defs0 = (withDefinedFunctions (concatMap snd commonChunks) noCommonDefs)
                { ownNames = ownBuiltinNames (concat configChunks ++ concatMap snd commonChunks) }
  commonResults <- traverse (\(i, c) -> (i,) <$> parseChunk input defs0 c) commonChunks
  let common = concat [ stmts | (_, CommonStanza (Stmt _ (SBlock stmts))) <- commonResults ]
  -- (after the built-in functions: see 'noCommonDefs')
  pure (commonResults, defs0 { commonCode = commonCode defs0 ++ common })

-- | A synthesized @\@config@ stanza providing `max_iters`\/`escape_radius`\/
-- `vanishing_radius`, meant to be appended to a parsed script's own stanzas
-- by 'Actor.Ensemble.buildEnsembleFromScript'\/'Actor.Ensemble.checkScript'
-- (not by 'parseScript' itself, which stays a pure grammar-level parse
-- with no semantic additions -- 'Actor.Script.ScriptSpec's own tests
-- check its *exact* stanza shape), so a project gets a real,
-- editable, auto-generated panel for these without the script author
-- declaring or wiring anything. A viewer's own `limit=`\/`escape=`\/
-- `vanish=` header attributes default to referencing these names now
-- (see 'validateViewerHeader'), rather than falling back to a
-- hard-coded constant, unless explicitly overridden to point at a
-- different variable. A script can declare its own `max_iters` (or
-- either of the other two) to change its default or label: see
-- 'withImplicitSettings', which is how this stanza should be added.
implicitBookkeepingStanza :: ParsedStanza
implicitBookkeepingStanza = ConfigStanza implicitSettingsTitle implicitSettings

implicitSettingsTitle :: String
implicitSettingsTitle = "Iteration settings"

implicitSettings :: [ConfigStmt]
implicitSettings =
  [ implicitDecl "max_iters"        IntegerT "Iteration limit: "  "100"
  , implicitDecl "escape_radius"    RealT    "Escape radius: "    "10"
  , implicitDecl "vanishing_radius" RealT    "Vanishing radius: " "0.0001"
  ]
  where
    implicitDecl :: String -> FSType -> String -> String -> ConfigStmt
    implicitDecl cdName fsTy label defaultSrc = ConfigDecl
      { cdRange = NoSourceRange
      , cdName
      , cdType = withType fsTy SomeType
      , cdDefault = either (error . ("INTERNAL ERROR: implicitBookkeepingStanza: " ++) . show)
                           id (parseParsedValue defaultSrc)
      , cdDefaultRange = NoSourceRange
      , cdDefaultSrc = defaultSrc
      , cdLabel = Just label
      , cdChoices = Nothing
      , cdPoint = Nothing
      }

-- | A script's stanzas, with the automatic settings of
-- 'implicitBookkeepingStanza' added. A setting the script declares
-- itself, in any @\@config@ stanza, is the script's own declaration
-- instead (it must have the same type), so a project can start with a
-- different vanishing radius, say. The automatic settings it doesn't
-- declare are added in an "Iteration settings" stanza at the end, which
-- joins the script's own @\@config "Iteration settings"@ tab if it has
-- one (stanzas with the same title share a tab).
withImplicitSettings :: [ParsedStanza] -> Either (SourceRange, String) [ParsedStanza]
withImplicitSettings stanzas = do
  let declared = Map.fromList
        [ (cdName d, d) | ConfigStanza _ body <- stanzas, d@ConfigDecl{} <- concatMap decls body ]
  forM_ implicitSettings $ \case
    ConfigDecl{cdName = name, cdType = ty}
      | Just d <- Map.lookup name declared, cdType d /= ty ->
          Left (cdRange d, "`" ++ name ++ "` is one of the automatic iteration settings, so it must be a "
                           ++ show ty ++ ", not a " ++ show (cdType d) ++ ".")
    _ -> pure ()
  let remaining = [ d | d@ConfigDecl{cdName} <- implicitSettings, cdName `Map.notMember` declared ]
  pure (stanzas ++ [ ConfigStanza implicitSettingsTitle remaining | not (null remaining) ])
  where
    decls = \case
      d@ConfigDecl{} -> [d]
      ConfigRow xs -> concatMap decls xs
      ConfigTabs ts -> concatMap (concatMap decls . snd) ts
      _ -> []

-- | Fill in every 'ConfigDecl's 'cdDefaultSrc' (the raw text of its own
-- @<- value@ expression), sliced out of the original script via
-- 'cdDefaultRange'. A post-processing
-- pass over the whole parse result, rather than something the grammar
-- does directly, because the grammar operates purely over
-- already-tokenized input -- it never has the original string in hand
-- to slice from.
fillDefaultSrcs :: String -> [ParsedStanza] -> [ParsedStanza]
fillDefaultSrcs input = map onStanza
  where
    onStanza = \case
      ConfigStanza t b -> ConfigStanza t (map onStmt b)
      t@ToolStanza{..} -> t { tsConfig = map onStmt tsConfig }
      c@ColorizerStanza{..} -> c { czConfig = map onStmt czConfig
                                 , czParams = [ p { cpDefaultSrc = sliceLine input (cpDefaultRange p) }
                                              | p <- czParams ] }
      v@ViewerStanza{..} -> v { vsColoring = [ c { czsValueSrc = sliceLine input (czsValueRange c) }
                                             | c <- vsColoring ] }
      c@CommonStanza{} -> c

    onStmt = \case
      d@ConfigDecl{..} -> d { cdDefaultSrc = sliceLine input cdDefaultRange }
      ConfigRow stmts  -> ConfigRow (map onStmt stmts)
      ConfigTabs tabs  -> ConfigTabs [ (l, map onStmt stmts) | (l, stmts) <- tabs ]
      other            -> other


-- | The text of a script on one line, at a source range.
sliceLine :: String -> SourceRange -> String
sliceLine src sr = case spanOfSourceRange sr of
  Just (InLine i s e) -> case drop i (lines src) of
    (line:_) -> take (e + 1 - s) (drop s line)
    []       -> ""
  _ -> ""

-- | Parse one stanza's own token span (as produced by 'splitStanzas',
-- without the enclosing file-level Indent\/Dedent) into its 'ParsedStanza'.
parseChunk :: String -> CommonDefs -> [SRToken] -> Either (SourceRange, String) ParsedStanza
parseChunk input defs chunk =
  case parse (scriptGrammar input (withDefinedFunctions chunk defs)) wrapped of
    Left err        -> Left (errorLocation &&& unlines . pp $ err)
    Right [estanza] -> estanza
    Right _         -> Left (NoSourceRange,
      "INTERNAL ERROR: Actor.Script.parseChunk was given a token span containing other than exactly one stanza.")
  where
    wrapped = SRToken Indent NoSourceRange : chunk ++ [SRToken Dedent NoSourceRange]

-- | Does this stanza's own token span start with @\@@ and the given keyword?
isChunk :: String -> [SRToken] -> Bool
isChunk name (_ : kw : _) = baseToken kw == Identifier name
isChunk _ _               = False

-- | Split a unified script's token stream (as produced by
-- 'tokenizeWithIndentation', which wraps the whole file in one outer
-- Indent\/Dedent pair) into one token span per stanza, dropping that
-- outer pair. Each span starts right at a top-level, line-initial \@
-- token and runs up to (but not including) the next one. This slices
-- the already-tokenized stream; it never re-tokenizes text.
--
-- Both conditions on where a stanza boundary can occur matter: a mid-
-- expression \@ (list indexing, e.g. @result \<- myList \@ 0@) sits at
-- the same *depth* as a stanza header, so depth alone isn't enough to
-- tell them apart -- it also has to be the first token on its line.
splitStanzas :: [SRToken] -> [[SRToken]]
splitStanzas allToks = case allToks of
  (i : rest@(_ : _))
    | baseToken i == Indent, baseToken (last rest) == Dedent ->
        reverse (go 0 True [] [] (init rest))
  _ -> [allToks]
  where
    go :: Int -> Bool -> [SRToken] -> [[SRToken]] -> [SRToken] -> [[SRToken]]
    go _ _ cur acc [] = if null cur then acc else reverse cur : acc
    go depth atLineStart cur acc (t : ts)
      | depth == 0, atLineStart, baseToken t == At, not (null cur) =
          go 0 False [t] (reverse cur : acc) ts
      | otherwise =
          go depth' atLineStart' (t : cur) acc ts
      where
        -- Indent/Dedent are zero-width, virtual tokens (indentation
        -- changes, not real line content), so they must *preserve*
        -- whatever line-start status came before them rather than reset
        -- it -- otherwise the first real token after a nested block
        -- closes (e.g. the next stanza's own `@`, right after an `if`/
        -- `on`/... block's closing Dedent) is wrongly seen as non-line-
        -- initial, and a real stanza boundary gets missed.
        atLineStart' = case baseToken t of
          Newline -> True
          Indent  -> atLineStart
          Dedent  -> atLineStart
          _       -> False
        depth' = case baseToken t of
          Indent -> depth + 1
          Dedent -> depth - 1
          _      -> depth

------------------------------------------------------------
-- Top-level grammar
------------------------------------------------------------

scriptGrammar :: forall r. String -> CommonDefs -> Grammar r (Prod r [Either (SourceRange, String) ParsedStanza])
scriptGrammar input defs = mdo

  -- Reuse the existing statement-level grammars for stanza bodies, rather
  -- than re-deriving assignment\/loop\/draw-command syntax here.
  viewerBody <- codeStatementsGrammar defs
  toolBody   <- toolBlocksGrammar defs

  value <- valueGrammarWithFunctions Set.empty (ownNames defs)
  ty    <- typeGrammar

  colon <- rule (token Colon <?> ":")
  nl    <- rule (token Newline <?> "end of line")
  quotedP <- rule (tokenMatch (\case { Quoted s -> Just s; _ -> Nothing }))

  ------------------------------------------------------------
  -- Headers
  ------------------------------------------------------------

  -- An attribute's value is usually a quoted string or a bare
  -- identifier (`pixelVar=px`), but several common shapes can also be
  -- written unquoted, since none of them need any help from quotes to
  -- know where the value ends -- each is a small, fixed-length run of
  -- tokens that can never be confused with the start of the next
  -- `name=value` pair (Earley explores every alternative in parallel,
  -- but only the interpretation that leaves no stray tokens before the
  -- next attribute or the header's closing newline survives to a full
  -- parse): a dimension (`size=600x600`), a signed whole number or
  -- decimal (`center=-0.5`), a fraction of either
  -- (`pixel size: 1/128`), and a boolean (`resizable=false`).
  --
  -- A decimal literal is reconstructed via 'showFFloat' (fixed-point
  -- *by construction*), never via plain `show` on a `Double`, which
  -- can render in scientific notation (e.g. `show (0.0001 :: Double)
  -- == "1.0e-4"`) -- the exact landmine `toUserString` already exists
  -- to dodge for `@config` defaults, and just as fatal here: `e` is
  -- the Euler's-number keyword, so a round-tripped "1.0e-4" would
  -- silently re-parse as `1.0 * e - 4`, not the original value, if it
  -- parsed at all. A whole number reconstructs via plain `show` on
  -- the `Integer` instead, which never uses scientific notation.
  numberLiteral <- rule (tokenMatch (\case
    NumberI n -> Just (Right n)
    NumberF f -> Just (Left f)
    _ -> Nothing))

  signedNumber <- rule
    ((showNumberLiteral . negateNumberLiteral <$> (token Minus *> numberLiteral))
     <|> (showNumberLiteral <$> numberLiteral))

  fractionValue <- rule
    ((\n d -> n ++ "/" ++ d) <$> signedNumber <*> (token Divide *> signedNumber))

  -- Dimensions (`size=600x600`) are always whole, non-negative pixel
  -- counts, so this deliberately doesn't go through
  -- `numberLiteral`/`signedNumber` above. No attribute takes one any
  -- more, but still parsing them lets an old `@viewer size=...`
  -- header reach 'validateViewerHeader's explanation of where window
  -- geometry went, rather than failing as a bare parse error.
  dimWidth <- rule (tokenMatch (\case { NumberI n -> Just n; _ -> Nothing }))

  dimensionValue <- rule
    ((\w h -> show w ++ "x" ++ h) <$> dimWidth <*> tokenMatch (\case
        Identifier ('x':ds@(_:_)) | all isDigit ds -> Just ds
        _ -> Nothing))

  boolValue <- rule (("true" <$ token True_) <|> ("false" <$ token False_))

  -- A point, `center=(1, -1/2)`, for a real viewer.
  pairValue <- rule
    ((\a b -> "(" ++ a ++ ", " ++ b ++ ")")
      <$> (token OpenParen *> (fractionValue <|> signedNumber))
      <*> (token Comma *> (fractionValue <|> signedNumber) <* token CloseParen))

  attrValue <- rule
    (quotedP <|> dimensionValue <|> fractionValue <|> boolValue <|> signedNumber <|> pairValue <|> ident)

  attr <- rule ((,) <$> ident <*> (token Equal *> attrValue))

  attrs <- rule (many attr)

  configHeader <- rule $
    withSourceRange $
      (\title as sr -> validateNoAttrs sr as >> pure title)
      <$> (token At *> tok "config" *> quotedP) <*> (attrs <* nl)

  -- The text a production read, as the script writes it (on one line).
  let raw p = withSourceRange ((\_ sr -> sliceLine input sr) <$> p)

  -- A value in a header's phrase: a name, a number (maybe negative), or
  -- anything in parentheses. (Anything longer would run on into the next
  -- phrase: `modulo the lattice τ over z` would multiply τ by `over`.)
  lineToken <- rule (satisfy (`notElem` [Newline, Indent, Dedent]))
  inParens <- rule (token OpenParen *> many (void (satisfy (`notElem` [Newline, Indent, Dedent, OpenParen, CloseParen]))
                                             <|> void inParens) <* token CloseParen)
  -- (a value of several parts without parentheses is read too, to say
  -- that it needs them; a plain number, like -1/2 or 2i, doesn't)
  let partToken = satisfy (\case
        Identifier n -> n `notElem` phraseWords
        t -> t `notElem` [Newline, Indent, Dedent, OpenParen, CloseParen, Comma, Equal, Colon])
  phraseValue <- rule $
        raw (void inParens)
    <|> raw (void (satisfy (\case
          Identifier n -> n `notElem` phraseWords
          t -> t `notElem` [Newline, Indent, Dedent, OpenParen, CloseParen, Comma, Equal, Colon, Minus])))
    <|> (\v -> if isPlainNumber v then v else needsParens ++ v)
          <$> raw (void ((:) <$> partToken <*> some partToken))
  phraseName <- rule (tokenMatch (\case { Identifier n | n `notElem` phraseWords -> Just n; _ -> Nothing }))
  the <- rule (void (optional (tok "the")))
  surface <- ruleChoice
    [ "plane" <$ tok "plane", "sphere" <$ tok "sphere", "disk" <$ tok "disk"
    , "halfplane" <$ (tok "half" *> token Minus *> tok "plane"), "halfplane" <$ tok "halfplane"
    -- (anything else, to say what a viewer can be on)
    , tokenMatch (\case { Identifier w | w `notElem` ["plane", "sphere", "disk", "half", "halfplane"] -> Just w; _ -> Nothing }) ]
  -- (an old `key=value` attribute, to say what replaces it)
  oldAttr <- rule ((\(k, v) -> [(oldAttrMarker ++ k, v)]) <$> attr)

  headerPhrase <- ruleChoice
    [ (\v -> [("for", v)]) <$> (tok "for" *> quotedP)
    , (\v -> [("shortcut", stripQuotes v)]) <$> (tok "with" *> tok "shortcut" *> raw (void lineToken))
    , (\v -> [("var", v)]) <$> (tok "over" *> phraseName)
    , (\x y -> [("xvar", x), ("yvar", y)])
        <$> (tok "over" *> token OpenParen *> phraseName) <*> (token Comma *> phraseName <* token CloseParen)
    , (\v -> [("view", v)]) <$> (tok "on" *> the *> surface)
    , (\v -> [("lattice", v)]) <$> (tok "modulo" *> the *> tok "lattice" *> phraseValue)
    , [("group", "modular")] <$ (tok "modulo" *> the *> tok "modular" *> tok "group")
    , (\g -> [("group", g)]) <$> (tok "modulo" *> the *> tok "group" *> phraseName)
    , (\c -> [(centeredMarker, c)]) <$> (tok "centered" *> tok "at" *> phraseValue)
    , oldAttr ]

  viewerHeader <- rule $
    withSourceRange $
      (\title as sr -> (sr, title, concat as))
      <$> (token At *> tok "viewer" *> quotedP) <*> (many headerPhrase <* nl)

  -- A `setup:` block, after a stanza's header: `name: value` lines (the
  -- value is the rest of the line), and a viewer's `coloring:` block.
  settingWord <- rule (tokenMatch (\case
    Identifier n -> Just n
    t -> lookup t wordlikeWords))
  setupLine <- rule $
    withSourceRange $
      (\ws v sr -> Left (sr, unwords ws, stripQuotes v))
      <$> some settingWord <*> (colon *> raw (void (some lineToken)) <* nl)
  setupItem <- ruleChoice [ setupLine, Right <$> coloringBlock ]
  setupBlock <- rule (tok "setup" *> colon *> nl *> token Indent *> many setupItem <* token Dedent)

  commonHeader <- rule $
    withSourceRange $
      (\as sr -> validateNoAttrs sr as)
      <$> (token At *> tok "common" *> attrs <* nl)

  toolHeader <- rule $
    withSourceRange $
      (\name as sr -> (sr, name, concat as))
      <$> (token At *> tok "tool" *> quotedP) <*> (many headerPhrase <* nl)

  -- `@overlay for "viewer"`
  overlayHeader <- rule $
    withSourceRange $
      (\as sr -> (sr,) <$> validateOverlayHeader sr (concat as))
      <$> (token At *> tok "overlay" *> many headerPhrase <* nl)

  ------------------------------------------------------------
  -- @config@ stanza bodies: variable declarations, text, buttons
  ------------------------------------------------------------

  choiceList <- rule $
    token OpenBrace *>
    ((:) <$> quotedP <*> many (token Comma *> quotedP))
    <* token CloseBrace

  -- NOTE: `as "label"` and `choice { ... }` both come
  -- *before* the `<-`, so the default-value expression is always the
  -- last thing on the line (immediately followed by `nl`), exactly like
  -- an ordinary `Let` statement's value. Putting them after the value
  -- instead would be genuinely ambiguous: since plain identifiers like
  -- `as`/`choice` are not reserved words, `value`'s own grammar
  -- is happy to treat e.g. `0 as "L"` as the implicit-multiplication/
  -- concatenation of `0`, the bare variable `as`, and the text literal
  -- `"L"` -- a second, equally valid parse of the same tokens.
  -- Captures the value expression's own span, separately from the
  -- whole declaration's ('configDecl's own `withSourceRange`) -- so a
  -- later caller with the original script text in hand can recover
  -- exactly the `<- ...` text the user wrote, not just the
  -- already-parsed 'ParsedValue'. See 'cdDefaultRange's doc comment.
  valueWithRange <- rule $
    withSourceRange ((\v sr -> (sr, v)) <$> value)

  configDecl <- rule $
    withSourceRange $
      (\name fsTy mlabel mchoices (valRange, val) sr ->
          validateConfigDecl sr name fsTy val valRange mlabel mchoices)
      <$> ident
      <*> (colon *> ty)
      <*> optional (tok "as" *> quotedP)
      <*> optional (tok "choice" *> choiceList)
      <*> (token ColonEquals *> valueWithRange <* nl)

  configText <- rule $
    (\s -> Right (ConfigText s)) <$> (token TextKeyword *> quotedP <* nl)

  -- `T : Table 2 of C`, with no default
  configTable <- rule $
    withSourceRange $
      (\name fsTy sr -> case fsTy of
          TableT{} -> Right (ConfigTable sr name (withType fsTy SomeType))
          _ -> Left (sr, "`" ++ name ++ "` needs a default value: `" ++ name ++ " : "
                         ++ withType fsTy ppType ++ " := ...`."))
      <$> ident
      <*> (colon *> ty <* nl)

  configButton <- rule $
    withSourceRange ((\s k c sr -> Right (ConfigButton sr s (maybe "" stripQuotes k) c))
      <$> (tok "button" *> quotedP)
      <*> optional (tok "with" *> tok "shortcut" *> raw (void lineToken))
      <*> optional (tok "enabled" *> token If *> raw (void (some lineToken))) <* nl)

  -- An indented `row:` block, the same shape as `on <event>:`/`if ...:`
  -- introduce an indented block elsewhere in this language -- its
  -- statements lay out side by side instead of stacked vertically.
  configRow <- rule $
    (\estmts -> ConfigRow <$> configStmts estmts) <$>
    (tok "row" *> colon *> nl *> token Indent *> many configStmt <* token Dedent)

  -- A `tab "Label":` block, holding one page of a tab group. Each block
  -- parses as a group of its own; 'configStmts' then merges consecutive
  -- groups, which keeps the grammar itself unambiguous.
  configTab <- rule $
    (\label estmts -> (\stmts -> ConfigTabs [(label, stmts)]) <$> configStmts estmts) <$>
    (tok "tab" *> quotedP) <*>
    (colon *> nl *> token Indent *> many configStmt <* token Dedent)

  configStmt <- ruleChoice [configDecl, configTable, configText, configButton, configRow, configTab]

  ------------------------------------------------------------
  -- Stanzas
  ------------------------------------------------------------

  configStanza <- rule $
    (\etitle estmts -> ConfigStanza <$> etitle <*> (configStmts estmts >>= noButtons))
    <$> configHeader <*> many configStmt

  -- A `coloring:` block, at the start of a viewer's code: one
  -- `name <- value` line for each setting of its colorizer to change.
  coloringSetting <- rule $
    withSourceRange $
      (\name (valRange, val) sr -> ColorizerSetting sr name val valRange "")
      <$> ident <*> (token LeftArrow *> valueWithRange <* nl)

  coloringBlock <- rule $
    withSourceRange $
      (\settings sr -> case firstDuplicate (map czsName settings) of
          Just dup -> Left (sr, "The `coloring:` block sets `" ++ dup ++ "` more than once.")
          Nothing -> Right settings)
      <$> (tok "coloring" *> colon *> nl *> token Indent *> many coloringSetting <* token Dedent)

  viewerStanza <- rule $
    (\(sr, title, phrases) msetup moldColoring code -> do
        forM_ moldColoring $ \_ ->
          Left (sr, "A viewer's `coloring:` block now goes inside its `setup:` block, indented under it.")
        let (settings, colorings) = partitionEithers (fromMaybe [] msetup)
        setupAttrs <- settingsAttrs sr "viewer" viewerSettings settings
        mcoloring <- case colorings of
          [] -> pure Nothing
          [c] -> Just <$> c
          _ -> Left (sr, "A viewer's `setup:` has one `coloring:` block.")
        ViewerHeader{..} <- validateViewerHeader sr title (resolveCentered phrases ++ setupAttrs)
        pure (ViewerStanza vhTitle vhCoord vhCenter vhPixelSize vhAspect vhView vhGroup vhGroupCenter vhIterLimit vhEscape vhVanish
                           vhPixelVar vhColorizer vhShowIf vhLattice vhLatticeCenter vhTiled (fromMaybe [] mcoloring) code (funNames defs) defs))
    <$> viewerHeader <*> optional setupBlock <*> optional coloringBlock
    <*> (withCommon defs <$> viewerBody)

  toolStanza <- rule $
    (\(sr, name, phrases) msetup edecls blocks -> do
        let (settings, colorings) = partitionEithers (fromMaybe [] msetup)
        unless (null colorings) $ Left (sr, "Only a viewer's `setup:` has a `coloring:` block.")
        setupAttrs <- settingsAttrs sr "tool" toolSettings settings
        ToolHeader{..} <- validateToolHeader sr name (phrases ++ setupAttrs)
        decls <- configStmts edecls
        noButtonShortcuts decls
        pure (ToolStanza thName thFor thShortcut thIcon
                         thDrawLayer thRefreshOnActivate thRefreshCanUpdate False decls blocks))
    <$> toolHeader <*> optional setupBlock <*> many configStmt <*> toolBody

  overlayStanza <- rule $
    (\ehdr edecls blocks -> do
        (sr, target) <- ehdr
        decls <- configStmts edecls
        validateOverlayBody sr decls blocks
        pure (ToolStanza "overlay" target "" Nothing overlayDrawLayer False False True decls blocks))
    <$> overlayHeader <*> many configStmt <*> toolBody

  commonStanza <- rule $
    (\ehdr body -> ehdr >> CommonStanza <$> validateCommonBody body)
    <$> commonHeader <*> viewerBody

  colorizerHeader <- rule $
    withSourceRange $
      (\name as msetup sr -> do
          let (settings, colorings) = partitionEithers (fromMaybe [] msetup)
          unless (null colorings) $ Left (sr, "Only a viewer's `setup:` has a `coloring:` block.")
          setupAttrs <- settingsAttrs sr "colorizer" colorizerSettings settings
          validateColorizerHeader sr name (concat as ++ setupAttrs))
      <$> (token At *> tok "colorizer" *> quotedP) <*> (many headerPhrase <* nl) <*> optional setupBlock

  -- (Not a top-level pair, `a, b`: the comma is between parameters.)
  paramDefault <- argumentGrammarWithFunctions (funNames defs) (ownNames defs)

  colorizerParam <- rule $
    (\name mdef -> case mdef of
        Nothing -> ColorizerParam name Nothing NoSourceRange ""
        Just (sr, v) -> ColorizerParam name (Just v) sr "")
    <$> ident
    <*> optional (token Equal *> withSourceRange ((\v sr -> (sr, v)) <$> paramDefault))

  colorizerParams <- rule $
    (:) <$> (token OpenParen *> colorizerParam)
        <*> (many (token Comma *> colorizerParam) <* token CloseParen)

  colorizerBlock <- codeBlockGrammar defs

  -- `define colorize(v, w):` and its block. Only one name is allowed, so
  -- that the stanza says plainly which code is the colorizer's.
  colorizerDefine <- rule $
    withSourceRange $
      (\params code sr -> case firstDuplicate (map cpName params) of
          Just dup -> Left (sr, "The colorizer's code has two parameters called `" ++ dup ++ "`.")
          Nothing -> Right (params, code))
      <$> (tok "define" *> tok "colorize" *> (fromMaybe [] <$> optional colorizerParams))
      <*> (colon *> nl *> colorizerBlock)

  colorizerStanza <- rule $
    (\ehdr estmts edef -> do
        (name, desc) <- ehdr
        stmts <- configStmts estmts >>= noButtons
        (params, code) <- edef
        -- (The @common statements its parameters' defaults use, too.)
        let withDefaults = Stmt NoSourceRange $ SBlock $
              [ Stmt NoSourceRange (SDecl (cpName p) Nothing v) | p <- params, Just v <- [cpDefault p] ]
              ++ [code]
        pure (ColorizerStanza name desc stmts params (commonUsedBy defs withDefaults) code))
    <$> colorizerHeader <*> many configStmt <*> (colorizerDefine <?> "the colorizer's code, `define colorize:`")

  stanza <- ruleChoice [configStanza, viewerStanza, toolStanza, overlayStanza, commonStanza, colorizerStanza]

  rule ((token Indent *> many stanza <* token Dedent) <?> "a unified project script")

------------------------------------------------------------
-- Header attribute validation
------------------------------------------------------------

-- | A @\@common@ stanza may only define things: its statements are
-- prepended to every viewer and tool script, so anything else (drawing,
-- assignments, loops) would run surprisingly often.
validateCommonBody :: ParsedCode -> Either (SourceRange, String) ParsedCode
validateCommonBody body = case body of
  Stmt _ (SBlock stmts) -> body <$ mapM_ check stmts
  _ -> body <$ check body
  where
    check (Stmt sr node) = case node of
      SDecl{} -> pure ()
      SFun{}  -> pure ()
      SProc{} -> pure ()
      SFunction{} -> pure ()
      SPass   -> pure ()
      _ -> Left (sr, "A @common stanza can only contain variable declarations "
                     ++ "(x := ... or x : T := ...), function definitions (f(x) := ... "
                     ++ "or function f(x): ...), and code definitions (define name: ...).")

validateNoAttrs :: SourceRange -> [(String, String)] -> Either (SourceRange, String) ()
validateNoAttrs sr = checkKnownAttrs sr []

-- | Check that every attribute name is one of the given known names (with
-- no duplicates), and return the attribute map on success.
checkKnownAttrs :: SourceRange -> [String] -> [(String, String)] -> Either (SourceRange, String) ()
checkKnownAttrs sr known attrs = do
  -- (an old `key=value` attribute says what's written instead now)
  forM_ attrs $ \(k, v) -> forM_ (stripPrefix oldAttrMarker k) $ \old ->
    Left (sr, oldAttrMessage old v)
  when (any ((== centeredMarker) . fst) attrs) $
    Left (sr, "`centered at` is the center of the fundamental domain of a `modulo the lattice` or a \
              \`modulo the group`, so it comes with one of those.")
  forM_ attrs $ \(k, v) -> forM_ (stripPrefix needsParens v) $ \v' ->
    Left (sr, "In a header, a value of more than one part goes in parentheses: "
              ++ init (attrDescription k) ++ " (" ++ v' ++ ")`, so that it's clear where it ends.")
  forM_ attrs $ \(k, _) ->
    unless (k `elem` known) $
      Left (sr, "This header doesn't say " ++ attrDescription k ++
            (if null known then ": it says nothing but its title."
             else case nub [ d | d <- map attrDescription known, not (":`" `isSuffixOf` d) ] of
                    [] -> "."
                    ds -> ": it can say " ++ intercalate ", " ds ++ "."))
  let seen = map fst attrs
  go Set.empty seen
  where
    go _ [] = Right ()
    go seen (k:ks)
      | k `Set.member` seen = Left (sr, "The header says " ++ attrDescription k ++ " twice.")
      | otherwise            = go (Set.insert k seen) ks

-- | The words a header's phrases start with (or read on with), which
-- aren't names in a phrase.
phraseWords :: [String]
phraseWords = ["over", "on", "modulo", "centered", "for", "with"]

-- | Whether a value is just a number, like @-0.5@, @-1/2@ or @2i@, which
-- is clear without parentheses.
isPlainNumber :: String -> Bool
isPlainNumber v = any (`elem` ("0123456789" :: String)) v && all (`elem` ("0123456789./ -i𝑖" :: String)) v

oldAttrMarker, centeredMarker, needsParens :: String
needsParens = "[needs parentheses] "
oldAttrMarker = "[old attribute] "
centeredMarker = "[centered at]"

-- | @centered at c@ is the center of the lattice's parallelogram, or of the
-- group's polygon, whichever the header has.
resolveCentered :: [(String, String)] -> [(String, String)]
resolveCentered as = map rename as
  where
    rename (k, v)
      | k == centeredMarker, any ((== "lattice") . fst) as = ("latticeCenter", v)
      | k == centeredMarker, any ((== "group") . fst) as = ("groupCenter", v)
      | otherwise = (k, v)

-- | The tokens the tokenizer makes of words, by the words.
wordlikeWords :: [(Token, String)]
wordlikeWords = [ (t, w) | (w, t) <- Map.toList wordlikeTokens ]

-- | A value without the quotes around it, if it's a quoted string.
stripQuotes :: String -> String
stripQuotes v = case v of
  '"' : rest@(_ : _) | last rest == '"', '"' `notElem` init rest -> init rest
  _ -> v

-- | The settings a stanza's @setup:@ block can have, by name, and the
-- attribute each one sets.
viewerSettings, toolSettings, colorizerSettings :: [(String, String)]
viewerSettings =
  [ ("center", "center"), ("pixel size", "pixelSize"), ("aspect", "aspect"), ("tiled", "tiled")
  , ("colorizer", "colorizer"), ("show if", "show_if"), ("iteration limit", "limit")
  , ("escape radius", "escape"), ("vanishing radius", "vanish") ]
toolSettings =
  [ ("icon", "icon"), ("draw layer", "drawLayer"), ("refresh on activate", "refreshOnActivate")
  , ("refresh can update", "refreshCanUpdate") ]
colorizerSettings = [ ("description", "description") ]

-- | A @setup:@ block's settings, as the attributes they set.
settingsAttrs :: SourceRange -> String -> [(String, String)] -> [(SourceRange, String, String)]
              -> Either (SourceRange, String) [(String, String)]
settingsAttrs _ kind table settings = do
  forM_ (zip [0 :: Int ..] settings) $ \(k, (sr, name, _)) ->
    when (name `elem` [ n | (j, (_, n, _)) <- zip [0 ..] settings, j < k ]) $
      Left (sr, "The `setup:` block sets `" ++ name ++ "` twice.")
  forM settings $ \(sr, name, v) -> case lookup name table of
    Just a -> Right (a, v)
    Nothing -> Left (sr, "A " ++ kind ++ "'s `setup:` has no `" ++ name ++ "` setting; it can have "
                         ++ intercalate ", " [ "`" ++ n ++ ":`" | (n, _) <- table ] ++ ".")

-- | How a header says an attribute now, for messages.
attrDescription :: String -> String
attrDescription = \case
  "var" -> "`over`"
  "xvar" -> "`over`"
  "yvar" -> "`over`"
  "view" -> "`on the ...`"
  "lattice" -> "`modulo the lattice`"
  "group" -> "`modulo the group`"
  "latticeCenter" -> "`centered at`"
  "groupCenter" -> "`centered at`"
  "for" -> "`for`"
  "shortcut" -> "`with shortcut`"
  k -> case [ n | (n, a) <- viewerSettings ++ toolSettings ++ colorizerSettings, a == k ] of
    n : _ -> "`" ++ n ++ ":`"
    [] -> "`" ++ k ++ "`"

-- | What replaces an old @key=value@ attribute.
oldAttrMessage :: String -> String -> String
oldAttrMessage k v
  | k `elem` ["size", "position", "resizable"] =
      "A viewer's window (its `" ++ k ++ "`) isn't part of the script: it's saved with the project."
  | k `notElem` (["var", "xvar", "yvar", "view", "lattice", "group", "latticeCenter", "groupCenter", "for", "shortcut", "pixelVar"]
                 ++ map snd (viewerSettings ++ toolSettings ++ colorizerSettings)) =
      "Headers don't take `key=value` attributes, and `" ++ k ++ "` isn't anything a header says."
  | otherwise = "Headers don't take `key=value` attributes any more: `" ++ k ++ "=" ++ v ++ "` is now " ++
  case k of
    "var" -> "`over " ++ v ++ "`, as in `@viewer \"Parameter plane\" over " ++ v ++ "`."
    "xvar" -> "`over (x, y)`, naming both of a real viewer's coordinates."
    "yvar" -> "`over (x, y)`, naming both of a real viewer's coordinates."
    "view" -> "`on the " ++ (if v == "halfplane" then "half-plane" else v) ++ "`."
    "lattice" -> "`modulo the lattice " ++ phrased v ++ "`."
    "group" | v == "modular" -> "`modulo the modular group`."
            | otherwise -> "`modulo the group " ++ v ++ "`."
    "latticeCenter" -> "`centered at " ++ phrased v ++ "`, after the `modulo the lattice`."
    "groupCenter" -> "`centered at " ++ phrased v ++ "`, after the `modulo the group`."
    "for" -> "`for \"" ++ v ++ "\"`, as in `@tool \"Trace\" for \"" ++ v ++ "\"`."
    "shortcut" -> "`with shortcut " ++ v ++ "`."
    "pixelVar" -> "gone: a viewer's pixel size is always `pixel_size`."
    _ -> case [ n | (n, a) <- viewerSettings ++ toolSettings ++ colorizerSettings, a == k ] of
      n : _ -> "a line in a `setup:` block, right after the header: `" ++ n ++ ": " ++ v ++ "`."
      [] -> "not something a header has."
  where
    phrased s = if all (`notElem` (" +-*/" :: String)) s then s else "(" ++ s ++ ")"

lookupAttr :: String -> [(String, String)] -> Maybe String
lookupAttr = lookup

-- | Render a number literal parsed from an unquoted attribute value
-- back to text that re-parses to the exact same value, without ever
-- using scientific notation. See the `numberLiteral`\/`signedNumber`
-- rules' own doc comment in 'scriptGrammar' for why that matters.
showNumberLiteral :: Either Double Integer -> String
showNumberLiteral = either (\d -> showFFloat Nothing d "") show

negateNumberLiteral :: Either Double Integer -> Either Double Integer
negateNumberLiteral = either (Left . negate) (Right . negate)

data ViewerHeader = ViewerHeader
  { vhTitle     :: String
  , vhCoord     :: Coordinate
  , vhCenter    :: Maybe String
  , vhPixelSize :: Maybe String
  , vhAspect    :: Maybe String
  , vhView      :: ViewKind
  , vhGroup     :: Maybe String
  , vhGroupCenter :: Maybe String
  , vhIterLimit :: Maybe String
  , vhEscape    :: Maybe String
  , vhVanish    :: Maybe String
  , vhPixelVar  :: Maybe String
  , vhColorizer :: Maybe String
  , vhShowIf    :: Maybe String
  , vhLattice   :: Maybe String
  , vhLatticeCenter :: Maybe String
  , vhTiled     :: Maybe String
  }

data ToolHeader = ToolHeader
  { thName    :: String
  , thFor     :: Maybe String
  , thShortcut :: String
  , thIcon    :: Maybe String
  , thDrawLayer         :: Int
  , thRefreshOnActivate :: Bool
  , thRefreshCanUpdate  :: Bool
  }

-- | Parse a `true`\/`false` attribute value, the same spelling the
-- language itself uses for boolean literals.
parseBoolAttr :: SourceRange -> String -> String -> Either (SourceRange, String) Bool
parseBoolAttr sr k = \case
  "true"  -> Right True
  "false" -> Right False
  v -> Left (sr, "The `" ++ k ++ "` attribute must be `true` or `false`, not `" ++ v ++ "`.")

-- | Parse an integer-valued attribute. May be quoted or not -- the
-- grammar's own @attrValue@ rule accepts a bare (optionally negative)
-- whole number directly now, not just via @ident@.
parseIntAttr :: SourceRange -> String -> String -> Either (SourceRange, String) Int
parseIntAttr sr k v = case readMaybe v of
  Just n  -> Right n
  Nothing -> Left (sr, "The `" ++ k ++ "` attribute must be a whole number, not `" ++ v ++ "`.")

optionalBoolAttr :: SourceRange -> String -> Bool -> [(String, String)] -> Either (SourceRange, String) Bool
optionalBoolAttr sr k def attrs = maybe (Right def) (parseBoolAttr sr k) (lookupAttr k attrs)


validateViewerHeader :: SourceRange
                      -> String
                      -> [(String, String)]
                      -> Either (SourceRange, String) ViewerHeader
validateViewerHeader sr vhTitle attrs = do
  -- Window geometry used to be set here too, but it belongs to the
  -- frontend showing the viewer rather than to the script, so it now
  -- lives in the project file's frontend-specific keys instead (e.g.
  -- `wx-properties:`). Explain that, rather than just calling the
  -- attribute unknown.
  forM_ attrs $ \(k, _) ->
    when (k `elem` ["size", "position", "resizable"]) $
      Left (sr, "The `" ++ k ++ "` attribute is no longer part of a `@viewer` stanza.")
  checkKnownAttrs sr
    [ "var", "xvar", "yvar", "view", "lattice", "group", "latticeCenter", "groupCenter"
    , "center", "pixelSize", "aspect", "limit", "escape", "vanish", "colorizer", "show_if", "tiled" ]
    attrs
  -- A beginner's first viewer doesn't need to think about a
  -- coordinate-variable name at all -- `z` is a reasonable default,
  -- and stays available as an explicit override for anyone who wants
  -- something else. A real viewer names both of its coordinates.
  vhCoord <- case (lookupAttr "var" attrs, lookupAttr "xvar" attrs, lookupAttr "yvar" attrs) of
    (Just _, Just _, _) -> Left (sr, varAndXY)
    (Just _, _, Just _) -> Left (sr, varAndXY)
    (mv, Nothing, Nothing) -> Right (ComplexCoordinate (fromMaybe "z" mv))
    (Nothing, Just x, Just y)
      | x == y -> Left (sr, "A real viewer is `over` two different coordinates, \
                            \but both are `" ++ x ++ "`.")
      | otherwise -> Right (RealCoordinates x y)
    (Nothing, Just _, Nothing) -> Left (sr, "A real viewer is `over (x, y)`, naming both of its coordinates.")
    (Nothing, Nothing, Just _) -> Left (sr, "A real viewer is `over (x, y)`, naming both of its coordinates.")
  let vhAspect = lookupAttr "aspect" attrs
  case (vhCoord, vhAspect) of
    (ComplexCoordinate _, Just _) ->
      Left (sr, "Only a real viewer (one `over (x, y)`) can have an \
                \`aspect:` setting: a complex viewer's pixels are always square.")
    _ -> Right ()
  vhView <- case lookupAttr "view" attrs of
    Nothing -> Right PlaneView
    Just "plane" -> Right PlaneView
    Just "sphere" -> Right SphereView
    Just "disk" -> Right DiskView
    Just "halfplane" -> Right HalfPlaneView
    Just v -> Left (sr, "A viewer is `on the plane`, `on the sphere`, `on the disk`, or `on the half-plane`, not `on the " ++ v ++ "`.")
  case (vhCoord, vhView) of
    (RealCoordinates _ _, SphereView) ->
      Left (sr, "Only a complex viewer (one `over z`) can be `on the sphere`: \
                \a real viewer's points are pairs of real numbers.")
    (RealCoordinates _ _, v) | v `elem` [DiskView, HalfPlaneView] ->
      Left (sr, "Only a complex viewer (one `over z`) can show the hyperbolic plane \
                \(`on the disk` or `on the half-plane`): a real viewer's points are pairs of real numbers.")
    _ -> Right ()
  let vhGroup = lookupAttr "group" attrs
      vhGroupCenter = lookupAttr "groupCenter" attrs
  when ((isJust vhGroup || isJust vhGroupCenter) && vhView `notElem` [DiskView, HalfPlaneView]) $
    Left (sr, "Only a viewer of the hyperbolic plane (`on the disk` or `on the half-plane`) can be `modulo` a group.")
  when (isJust vhGroupCenter && isNothing vhGroup) $
    Left (sr, "`centered at` is the center of the group's fundamental polygon: it needs a `modulo the group` too.")
  pure ViewerHeader
    { vhTitle, vhCoord, vhAspect, vhView, vhGroup, vhGroupCenter
    , vhCenter
    = lookupAttr "center" attrs
    , vhPixelSize = lookupAttr "pixelSize" attrs
    -- An omitted `limit=`/`escape=`/`vanish=`/`pixelVar=` falls back to
    -- a reference to the automatically-provided `max_iters`/
    -- `escape_radius`/`vanishing_radius`/`pixel_size` name (see
    -- parseScript's own synthesized `@config` group for the first
    -- three; `pixel_size` is always bound as a plain `Let`, needing no
    -- such group) -- these attributes remain available as an explicit
    -- override, for a script that wants a differently-named variable
    -- instead.
    , vhIterLimit = lookupAttr "limit"    attrs <|> Just "max_iters"
    , vhEscape    = lookupAttr "escape"   attrs <|> Just "escape_radius"
    , vhVanish    = lookupAttr "vanish"   attrs <|> Just "vanishing_radius"
    , vhPixelVar  = lookupAttr "pixelVar" attrs <|> Just "pixel_size"
    , vhColorizer = lookupAttr "colorizer" attrs
    , vhShowIf    = lookupAttr "show_if" attrs
    , vhLattice   = lookupAttr "lattice" attrs
    , vhLatticeCenter = lookupAttr "latticeCenter" attrs
    , vhTiled     = lookupAttr "tiled" attrs
    }

  where
    varAndXY = "A viewer is `over` either one complex coordinate (`over z`) or two \
               \real ones (`over (x, y)`), not both."

validateColorizerHeader :: SourceRange -> String -> [(String, String)]
                        -> Either (SourceRange, String) (String, Maybe String)
validateColorizerHeader sr name attrs = do
  checkKnownAttrs sr ["description"] attrs
  when (null name || '(' `elem` name) $
    Left (sr, "A colorizer's name can't be empty, or contain `(`.")
  pure (name, lookupAttr "description" attrs)

-- | The @\@common@ statements some code uses.
commonUsedBy :: CommonDefs -> ParsedCode -> [Stmt]
commonUsedBy defs code = case withCommon defs (Stmt NoSourceRange (SBlock [code])) of
  Stmt _ (SBlock stmts) -> take (length stmts - 1) stmts
  _ -> []

validateToolHeader :: SourceRange
                    -> String
                    -> [(String, String)]
                    -> Either (SourceRange, String) ToolHeader
validateToolHeader sr thName attrs = do
  checkKnownAttrs sr ["for", "shortcut", "icon", "drawLayer", "refreshOnActivate", "refreshCanUpdate"] attrs
  thDrawLayer <- maybe (Right 100) (parseIntAttr sr "drawLayer") (lookupAttr "drawLayer" attrs)
  thRefreshOnActivate <- optionalBoolAttr sr "refreshOnActivate" True attrs
  thRefreshCanUpdate  <- optionalBoolAttr sr "refreshCanUpdate" False attrs
  pure ToolHeader
    { thName, thDrawLayer, thRefreshOnActivate, thRefreshCanUpdate
    , thFor      = lookupAttr "for" attrs
    , thShortcut = fromMaybe "" (lookupAttr "shortcut" attrs)
    , thIcon     = lookupAttr "icon" attrs
    }

-- | The draw layer of a viewer's overlay: below every tool's (whose
-- @drawLayer=@ is any other 'Int'; layers are drawn in increasing order).
overlayDrawLayer :: Int
overlayDrawLayer = minBound

-- | An overlay's header can only say which viewer it's for: it's never
-- selected, so it has no shortcut or icon, it's always drawn below the
-- tools, and it only ever refreshes.
validateOverlayHeader :: SourceRange -> [(String, String)] -> Either (SourceRange, String) (Maybe String)
validateOverlayHeader sr attrs = do
  forM_ attrs $ \(k, _) -> when (k /= "for") $
    Left (sr, "An overlay's header can only say `for \"viewer\"`, not " ++ attrDescription k ++ ": it isn't a tool " ++
              "that gets selected, and it's always drawn above the viewer and below its tools.")
  pure (lookupAttr "for" attrs)

-- | An overlay has an @on refresh:@ block, buttons (each with its
-- @on button@ block), and @on timer@ blocks, and nothing else: no
-- settings of its own.
validateOverlayBody :: SourceRange -> [ConfigStmt] -> [ParsedToolBlock] -> Either (SourceRange, String) ()
validateOverlayBody sr decls blocks = do
  buttons <- forM decls $ \case
    ConfigButton bsr label _ _ -> pure (bsr, label)
    _ -> Left (sr, "An overlay only declares buttons: it has no panel, since it's never selected. " ++
                   "Declare its settings in a `@config` stanza instead.")
  let handled = [ ev | ev <- map toolBlockEvent blocks, ev `notElem` ["on refresh", "on timer"] ]
      handlerFor label = "on button \"" ++ label ++ "\""
  forM_ handled $ \ev -> unless (ev `elem` map (handlerFor . snd) buttons) $
    Left (sr, if "on button" `isPrefixOf` ev
                then "This overlay has an `" ++ ev ++ ":` block, but no `button` with that label."
                else "An overlay only has an `on refresh:` block, its buttons' `on button` blocks, " ++
                     "and `on timer` blocks; " ++
                     "it can't have an `" ++ ev ++ ":` block.")
  forM_ buttons $ \(bsr, label) -> unless (handlerFor label `elem` handled) $
    Left (bsr, "The button \"" ++ label ++ "\" needs an `" ++ handlerFor label ++ ":` block, to say what it does.")
  forM_ (buttons \\ nubBy ((==) `on` snd) buttons) $ \(bsr, label) ->
    Left (bsr, "This overlay has two buttons labelled \"" ++ label ++ "\".")
  when (null blocks) $
    Left (sr, "An overlay needs an `on refresh:` block, to draw what it shows, a button, or a timer.")

-- | Only an overlay's buttons have shortcuts: a tool's buttons are in its
-- panel, and its shortcut selects the tool.
noButtonShortcuts :: [ConfigStmt] -> Either (SourceRange, String) ()
noButtonShortcuts = mapM_ $ \case
  ConfigButton sr label k _ | not (null k) ->
    Left (sr, "Only an `@overlay`'s buttons have shortcuts; the button \"" ++ label ++ "\" is in its tool's panel.")
  ConfigRow xs -> noButtonShortcuts xs
  ConfigTabs ts -> mapM_ (noButtonShortcuts . snd) ts
  _ -> pure ()

------------------------------------------------------------
-- Config declaration validation
------------------------------------------------------------

validateConfigDecl :: SourceRange
                    -> String
                    -> FSType
                    -> ParsedValue
                    -> SourceRange
                    -> Maybe String
                    -> Maybe [String]
                    -> Either (SourceRange, String) ConfigStmt
validateConfigDecl sr name fsTy val valRange mlabel mchoices = do
  case fsTy of
    TableT{} -> Left (sr, "A table starts out empty, so it can't have a default value: write `"
                          ++ name ++ " : " ++ withType fsTy ppType ++ "`.")
    _ -> Right ()
  case mchoices of
    Just _ | fsTy /= IntegerT ->
      Left (sr, "`choice { ... }` can only be used with a ℤ-typed declaration (`" ++
                name ++ "` has type " ++ withType fsTy ppType ++ ").")
    _ -> Right ()
  pure ConfigDecl
    { cdRange = sr, cdName = name, cdType = withType fsTy SomeType
    , cdDefault = val, cdDefaultRange = valRange, cdDefaultSrc = ""
    , cdLabel = mlabel, cdChoices = mchoices
    , cdPoint = if hasSpherePoint fsTy then Just fsTy else Nothing
    }

-- | Whether a type has points of the sphere in it, which only code (not
-- a field) can hold for now (see "Language.Code.Projective").
hasSpherePoint :: FSType -> Bool
hasSpherePoint = \case
  ProjectiveT -> True
  ExtComplexT -> True
  Pair a b -> hasSpherePoint a || hasSpherePoint b
  ListT t -> hasSpherePoint t
  TableT _ t -> hasSpherePoint t
  _ -> False

firstDuplicate :: Ord a => [a] -> Maybe a
firstDuplicate = go Set.empty
  where
    go _ [] = Nothing
    go seen (x:xs)
      | x `Set.member` seen = Just x
      | otherwise           = go (Set.insert x seen) xs
