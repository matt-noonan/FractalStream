module Language.Parser.Tokenizer
  ( Token(..)
  , SRToken(..)
  , tokenize
  , tokenizeWithIndentation
  , commentRanges
  , wordlikeTokens
  , identifierName
  , functionDefinitionBody
  , definedFunctionNames
  , definedCodeNames
  ) where

import FractalStream.Prelude

import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.Text.Normalize as Normalize
import Data.Char
import Data.Ord

import Language.Parser.SourceRange

------------------------------------------------------
-- Token types
------------------------------------------------------

data Token
  = NumberI Integer
  | NumberF Double
  | Plus
  | Minus
  | Times
  | Divide
  | IntegerDivide
  | Caret
  | Bar
  | Identifier String
  | Junk Char
  | ScientificNotation String
    -- ^ A number written like @3.5e-2@: what scientific notation would
    -- make of it isn't what it means here (where e is Euler's number,
    -- so it reads as 3.5e - 2), so no grammar accepts it, and
    -- 'Language.Parser.parse' reports it with an explanation instead.
  | OpenParen
  | CloseParen
  | OpenBracket
  | CloseBracket
  | OpenBrace
  | CloseBrace
  | Comma
  | Colon
  | Semicolon
  | Equal
  | ExactlyEqual
  | NotEqual
  | GreaterThan
  | LessThan
  | GreaterThanOrEqual
  | LessThanOrEqual
  | Indent
  | Dedent
  | Newline
  | If
  | Then
  | Else
  | Euler
  | Pi
  | I
  | True_
  | False_
  | Or_
  | And_
  | Not_
  | ColonEquals
  | Prime
  | Compose
  | LeftArrow
  | RightArrow
  | Escapes
  | Vanishes
  | Stops
  | Iterations
  | ClickKeyword
  | DragKeyword
  | TimesKeyword
  | Stuck
  | Quoted String
  | TextKeyword
  | AppendKeyword
  | PrependKeyword
  | JoinKeyword
  | RemoveKeyword
  | FindKeyword
  | TransformKeyword
  | RangeKeyword
  | DiffKeyword
  | ToKeyword
  | At
  | AtAt
  | Ampersand
    -- ^ @&@, marking a @define@'s parameter that is the caller's variable itself
  | LengthKeyword
  | PreviousKeyword
  | PartialSign
    -- ^ @∂@, as in @∂f/∂z@ (@partial(f, z)@)
  | DiffSign
    -- ^ @ⅆ@ (double-struck italic small d: Unicode's differential d), as in @ⅆf/ⅆz@ (@diff(f, z)@)
  | Infinity
    -- ^ @∞@, the point at infinity of Ĉ
  deriving (Eq, Ord, Show)

instance IsString Token where fromString = Identifier

data SRToken = SRToken
  { baseToken :: Token
  , tokenSourceRange :: SourceRange
  }
  deriving (Show)

-- | CAUTION! Sketchy Eq instance ahead!
instance Eq SRToken where
  t1 == t2 = baseToken t1 == baseToken t2


------------------------------------------------------
-- Tokenization
------------------------------------------------------

tokenize :: String -> [SRToken]
tokenize = tokenize' .
  zipWith (\i c -> let p = Pos 0 i in (c, SourceRange p p)) [0..]

commentRanges :: String -> [(Int, Int)]
commentRanges = comments . zip [0..]
  where
    comments :: [(Int, Char)] -> [(Int, Int)]
    comments = \case
      ((i, '#') : etc) ->
        let comment = takeWhile ((/= '\n') . snd) etc
        in (i, i + length comment) : comments (dropWhile ((/= '\n') . snd) etc)
      (_ : etc) -> comments etc
      [] -> []

tokenizeWithIndentation :: String -> [SRToken]
tokenizeWithIndentation
         = ([SRToken Indent NoSourceRange] ++)
         . (++ [SRToken Dedent NoSourceRange])
         . concatMap toTok
         . block
         . map observeSpaces
         . joinLineContinuations
         . filter (not . all (isSpace . fst))
         . map dropComments
         . map (\(r, xs) -> map (\(c, x) -> let p = Pos r c
                                            in (x, SourceRange p p)) xs)
         . zip [0..]
         . map (zip [0..])
         . lines
  where
    dropComments :: SRString -> SRString
    dropComments = \case
      []      -> []
      (q0@('"',_):etc) -> let (quoted, cs) = skipString etc
                       in (q0 : quoted) ++ dropComments cs
      (('#',_):_) -> []
      (c:cs)  -> c : dropComments cs

    observeSpaces :: SRString -> (Int, SRString)
    observeSpaces s = (length (takeWhile (isSpace . fst) s)
                      , dropWhile (isSpace . fst) s)

    -- Dedent all lines by n spaces
    extract :: Int -> [(Int, SRString)] -> ([TokenGroup], [(Int, SRString)])
    extract n ss =
      let ss'  = takeWhile ((>= n) . fst) ss
          ss'' = dropWhile ((>= n) . fst) ss
      in (block [(m - n, x) | (m,x) <- ss'], ss'')

    block :: [(Int, SRString)] -> [TokenGroup]
    block = \case
      [] -> []
      ((n,s) : ss)
        | n == 0 -> Single (tokenize' s) : block ss
        | n > 0 ->
            let (is, ss') = extract n ss
            in Group (tokenize' s) is : block ss'
      _ -> error "bad indent"

-- | Decode the escape sequences in a quoted string: a backslash followed by
-- a quote, another backslash, @n@, or @t@. Any other backslash is kept.
unescape :: String -> String
unescape = \case
  '\\' : c : rest | Just c' <- lookup c escapes -> c' : unescape rest
  c : rest -> c : unescape rest
  [] -> []
  where escapes = [('"', '"'), ('\\', '\\'), ('n', '\n'), ('t', '\t')]

skipString :: SRString -> (SRString, SRString)
skipString = go []
  where go acc = \case
          (c1@('\\',_) : c2 : etc) -> go (c2 : c1 : acc) etc
          (q@('"',_) : etc) -> (reverse (q : acc), etc)
          (c : etc) -> go (c : acc) etc
          [] -> (reverse acc, [])


------------------------------------------------------
-- Internals
------------------------------------------------------

-- | What an identifier goes on with, after its first letter: letters,
-- digits, @_@, and combining marks (so @x̂@, x with a combining hat, is
-- an identifier).
-- (ⅆ is the d of ⅆf/ⅆz, so it ends a name: ⅆaⅆb is two; ℘, Weierstrass's
-- elliptic function, is a math symbol rather than a letter, but a name)
identChar :: Char -> Bool
identChar c = (isAlphaNum c && not (c `elem` superscripts) && (c /= '⁻') && (c /= 'ⅆ'))
              || c == '_' || c == '℘' || isMark c

-- | An identifier's name, as written: in Unicode's composed form (NFC),
-- so that names that look the same are the same however they were
-- typed (@â@ is one character, U+00E2, on most keyboards, but @a@ and a
-- combining hat, U+0302, when it's typed as @\\hat a@).
identifierName :: String -> String
identifierName = Text.unpack . Normalize.normalize Normalize.NFC . Text.pack

opTokens :: [(String, Token)]
opTokens = sortOn (\x -> (Down (length (fst x)), x)) $
  [ ("+", Plus), ("-", Minus), ("*", Times), ("×", Times)
  , ("//", IntegerDivide), ("/", Divide)
  , ("^", Caret), ("|", Bar), ("(", OpenParen), (")", CloseParen)
  , ("[", OpenBracket), ("]", CloseBracket)
  , ("{", OpenBrace), ("}", CloseBrace)
  , (",", Comma), (":", Colon), (";", Semicolon)
  , (":=", ColonEquals), ("≔", ColonEquals)
  , ("'", Prime), ("′", Prime)
  , ("∘", Compose)
  , (">", GreaterThan), ("<", LessThan)
  , ("===", ExactlyEqual), ("≡", ExactlyEqual)
  , ("==", Equal), ("=", Equal)
  , (">=", GreaterThanOrEqual), ("<=", LessThanOrEqual)
  , ("≥", GreaterThanOrEqual), ("≤", LessThanOrEqual)
  , ("!=", NotEqual), ("=/=", NotEqual), ("≠", NotEqual)
  , ("->", RightArrow), ("<-", LeftArrow)
  , ("⭢", RightArrow), ("⭠", LeftArrow)
  , ("→", RightArrow), ("←", LeftArrow)
  , ("⟼", RightArrow), ("↦", RightArrow)
  , ("⟶", RightArrow), ("⟵", LeftArrow)
  , ("@", At), ("@@", AtAt), ("&", Ampersand)
  , ("∂", PartialSign), ("ⅆ", DiffSign), ("∞", Infinity)
  ]

longestMatchingOperator :: SRString -> Maybe (SRToken, SRString)
longestMatchingOperator cs =
  listToMaybe [ ( SRToken t (mconcat $ map snd $ take (length s) cs)
                , drop (length s) cs)
              | (s, t) <- opTokens, s `isPrefixOf` (map fst cs) ]

-- | The words with a meaning of their own, which can't name variables.
wordlikeTokens :: Map String Token
wordlikeTokens = Map.fromList
  [ ("if", If), ("then", Then), ("else", Else)
  , ("e", Euler), ("𝑒", Euler)
  , ("pi", Pi), ("π", Pi)
  , ("i", I), ("𝑖", I)
  , ("true", True_), ("false", False_)
  , ("or", Or_), ("and", And_), ("not", Not_)
  , ("escapes", Escapes), ("escaped", Escapes)
  , ("vanishes", Vanishes), ("vanished", Vanishes)
  , ("stops", Stops), ("stopped", Stops)
  , ("iterations", Iterations), ("times", TimesKeyword)
  , ("click", ClickKeyword), ("drag", DragKeyword)
  , ("stuck", Stuck)
  , ("text", TextKeyword)
  , ("append", AppendKeyword), ("prepend", PrependKeyword)
  , ("join", JoinKeyword), ("remove", RemoveKeyword)
  , ("find", FindKeyword), ("transform", TransformKeyword)
  , ("range", RangeKeyword), ("length", LengthKeyword)
  , ("diff", DiffKeyword), ("previous", PreviousKeyword)
  , ("to", ToKeyword)
  ]

data TokenGroup
  = Group [SRToken] [TokenGroup]
  | Single [SRToken]
  deriving (Eq, Show)

toTok :: TokenGroup -> [SRToken]
toTok (Single s) = s ++ [SRToken Newline NoSourceRange]
toTok (Group s xs) = [SRToken Indent NoSourceRange] ++ s ++
                     [SRToken Newline NoSourceRange] ++
                     concatMap toTok xs ++ [SRToken Dedent NoSourceRange]

tokenize' :: SRString -> [SRToken]
tokenize' = \case
  -- Done!
  [] -> []

  -- Skip whitespace
  (c:cs) | isSpace (fst c) -> tokenize' cs

  -- Skip comments
  (('#',_):_) -> []

  -- Tokenize quotes
  (('"', srq) : etc) ->
    let (body, etc') = skipString etc
        txt = unescape $ map fst $ take (length body - 1) body
        sr = mconcat (srq : map snd body)
    in SRToken (Quoted txt) sr : tokenize' etc'

  -- Something that looks like scientific notation (@3.5e-2@, @2e5@, no
  -- spaces anywhere) gets a token of its own, so that it can be
  -- reported rather than silently read as 3.5e - 2.
  cs@(d:_)
    | isDigit (fst d)
    , Just (sci, rest) <- scientific cs ->
        SRToken (ScientificNotation (map fst sci)) (mconcat (map snd sci)) : tokenize' rest

  -- Tokenize positive numbers
  cs@(d:_)
    | isDigit (fst d) ->
        let ds = takeWhile (isDigit . fst) cs
        in case dropWhile (isDigit . fst) cs of
          (('.',sr) : cs'@(d' : _))
            | isDigit (fst d') ->
                let ds' = ds <> [('.', sr)] <> takeWhile (isDigit . fst) cs'
                in SRToken (NumberF (read $ map fst ds')) (mconcat $ map snd ds')
                   : tokenize' (dropWhile (isDigit . fst) cs')
          cs' -> SRToken (NumberI (read $ map fst ds)) (mconcat $ map snd ds)
                 : tokenize' cs'


  -- Tokenize the ⁻, ⁰, ¹, ², ³, ⁴, ⁵, ⁶, ⁷, ⁸, ⁹ superscripts
  (('⁻',sr):cs@(d:_))
    | fst d `elem` superscripts ->
        let ds  = takeWhile ((`elem` superscripts) . fst) cs
            cs' = dropWhile ((`elem` superscripts) . fst) cs
         in SRToken Caret NoSourceRange
            : SRToken (NumberI (negate $ superscriptNumber (map fst ds)))
                    (sr <> mconcat (map snd ds))
            : tokenize' cs'
  cs@(d:_)
    | fst d `elem` superscripts ->
        let ds  = takeWhile ((`elem` superscripts) . fst) cs
            cs' = dropWhile ((`elem` superscripts) . fst) cs
         in SRToken Caret NoSourceRange
            : SRToken (NumberI (superscriptNumber (map fst ds)))
                    (mconcat (map snd ds))
            : tokenize' cs'

  -- Tokenize special operators
  cs | Just (tok, cs') <- longestMatchingOperator cs
       -> tok : tokenize' cs'

  -- `_` on its own: a part of a tuple that isn't wanted, `(a, _) := t`
  -- (see "Language.Code.Tuples"); a name can't start with one
  (('_', sr) : cs) | not (any (identChar . fst) (take 1 cs)) ->
    SRToken (Identifier "_") sr : tokenize' cs

  -- Tokenize identifiers
  cs@(c:_) | (isAlpha (fst c) || fst c == '℘') && not (fst c `elem` superscripts) && (fst c /= '⁻') ->
               let ds = takeWhile (identChar . fst) cs
                   cs' = dropWhile (identChar . fst) cs
                   name = identifierName (map fst ds)
                   tok = case Map.lookup name wordlikeTokens of
                     Just t  -> t
                     Nothing -> Identifier name
               in SRToken tok (mconcat (map snd ds)) : tokenize' cs'

  -- Otherwise, grab a junk character
  ((c, sr):cs) -> SRToken (Junk c) sr : tokenize' cs


superscripts :: String
superscripts = "⁰¹²³⁴⁵⁶⁷⁸⁹"

superscriptNumber :: String -> Integer
superscriptNumber = go 0
  where
    go acc = let next i = go (10 * acc + i)
             in \case
      [] -> acc
      ('⁰':xs) -> next 0 xs
      ('¹':xs) -> next 1 xs
      ('²':xs) -> next 2 xs
      ('³':xs) -> next 3 xs
      ('⁴':xs) -> next 4 xs
      ('⁵':xs) -> next 5 xs
      ('⁶':xs) -> next 6 xs
      ('⁷':xs) -> next 7 xs
      ('⁸':xs) -> next 8 xs
      ('⁹':xs) -> next 9 xs
      _ -> error "should be impossible"

type SRString = [(Char, SourceRange)]

-- Handle ... / … line continuation markers
joinLineContinuations :: [SRString] -> [SRString]
joinLineContinuations = \case
  [] -> []
  (x:xs) -> case hasLineContinuation x of
    Nothing -> x : joinLineContinuations xs
    Just x' -> case joinLineContinuations xs of
      (y:ys) -> (x' ++ y) : ys
      []     -> [x] -- leave the hanging ellipsis so we get a parse error later

hasLineContinuation :: SRString -> Maybe SRString
hasLineContinuation line = case dropWhile (isSpace . fst) (reverse line) of
  ('.',_):('.',_):('.',_):line' -> Just (reverse line')
  ('…',_):line' -> Just (reverse line')
  _ -> Nothing

-- | Split a number that looks like scientific notation off the front of
-- the input: digits, optionally a decimal point and more digits, then an
-- @e@ or @E@, optionally a sign, and at least one digit, all with no
-- spaces (e.g. @3.5e-2@ or @2e5@). Written with spaces, as in @3.5 e - 2@,
-- it's ordinary arithmetic with Euler's number, and isn't split off.
scientific :: SRString -> Maybe (SRString, SRString)
scientific cs =
  let (whole, afterWhole) = span (isDigit . fst) cs
      (fraction, afterNumber) = case afterWhole of
        (p@('.', _) : more@(d : _))
          | isDigit (fst d) -> let (ds, rest) = span (isDigit . fst) more in (p : ds, rest)
        _ -> ([], afterWhole)
  in case afterNumber of
       (e : afterE) | fst e `elem` ("eE" :: String) ->
         let (sign, afterSign) = case afterE of
               (s : rest) | fst s `elem` ("+-" :: String) -> ([s], rest)
               _ -> ([], afterE)
         in case span (isDigit . fst) afterSign of
              (digits@(_ : _), rest) | not (null whole) ->
                Just (whole ++ fraction ++ [e] ++ sign ++ digits, rest)
              _ -> Nothing
       _ -> Nothing

-- | If these tokens, which follow a name, are a function definition's
-- parameters, @(x, y) :=@, the tokens after the @:=@.
functionDefinitionBody :: [Token] -> Maybe [Token]
functionDefinitionBody = \case
  OpenParen : rest -> params rest
  _ -> Nothing
  where
    -- (`&x` is a parameter too)
    params = \case
      Ampersand : rest -> param rest
      rest -> param rest
    param = \case
      Identifier _ : CloseParen : ColonEquals : rest -> Just rest
      Identifier _ : Comma : rest -> params rest
      _ -> Nothing

-- | The names of the blocks of code (@define f@) defined at the start of
-- a line.
definedCodeNames :: [Token] -> [String]
definedCodeNames = go True
  where
    go atStart = \case
      Identifier "define" : Identifier f : rest | atStart -> f : go False rest
      t : rest -> go (t `elem` [Newline, Indent, Dedent]) rest
      [] -> []

-- | The names of the functions defined in the given tokens: a definition
-- is a name, its parameters in parentheses, then @:=@, starting a line.
definedFunctionNames :: [Token] -> [String]
definedFunctionNames = go True
  where
    go atStart = \case
      Identifier f : rest
        | atStart, Just _ <- functionDefinitionBody rest -> f : go False rest
      Identifier "function" : Identifier f : rest@(OpenParen : _)
        | atStart -> f : go False rest
      t : rest -> go (t `elem` [Newline, Indent, Dedent]) rest
      [] -> []
