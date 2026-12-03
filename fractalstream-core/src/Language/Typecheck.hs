module Language.Typecheck
  ( TC(..)
  , Expected(..)
  , TCError(..)
  , internal
  , isTypeError
  , catchTypeError
  , advise
  , blockFunctionCallAdvice
  , ppError
  , clickPointVar
  , dragStartVar
  , dragEndVar
  , eventPointWord

  -- * Utility functions and types
  , declareVar
  , DeclaredVar(..)
  , findVar
  , FoundVar(..)
  , findVarAtType
  ) where

import FractalStream.Prelude

import Language.Type
import Language.Environment
import Language.Parser.SourceRange
import Language.Stdlib (withoutStdlibPrefix)

----------------------------------------------------
-- A monad for the type- and environment-checking
-- stage after the immediate parse.
----------------------------------------------------

newtype TC a = TC (Either TCError a)
  deriving (Show, Functor, Applicative, Monad, MonadError TCError)

newtype Expected t = Expected t
  deriving Show

data TCError
  = Surprise SourceRange String String (Expected String)
  | MissingName SourceRange String
  | MissingFunction SourceRange String
  | MissingCode SourceRange String
  | AlreadyDefined SourceRange String
  | BadConversion SourceRange SomeType (Expected SomeType)
  | Advice SourceRange String
  | DiffNotImplemented SourceRange String
  | DiffInputMustBeVariable SourceRange
  | Internal TCError
  deriving Show

internal :: TCError -> TCError
internal e = case e of
  Internal _ -> e
  _ -> Internal e

catchTypeError :: MonadError TCError m => m a -> (TCError -> m a) -> m a
catchTypeError x action =
  catchError x (\e -> if isTypeError e then action e else throwError e)

isTypeError :: TCError -> Bool
isTypeError = \case
  Surprise{} -> True
  BadConversion{} -> True
  _ -> False

instance HasErrorLocation TCError where
  errorLocation = \case
    Surprise sr _ _ _          -> sr
    MissingName sr _           -> sr
    MissingFunction sr _       -> sr
    MissingCode sr _           -> sr
    AlreadyDefined sr _        -> sr
    BadConversion sr _ _       -> sr
    Advice sr _                -> sr
    DiffNotImplemented sr _    -> sr
    DiffInputMustBeVariable sr -> sr
    Internal e -> errorLocation e

instance PrettyPrint TCError where
  pp = (:[]) . ppError

-- (a standard library function is named as scripts write it: see
-- "Language.Stdlib")
-- | The points a tool's handlers are given, by the keywords that name
-- them: @click@ (in @on click:@ and @on double-click:@), and @drag start@
-- and @drag end@ (in @on drag:@ and @on drag-finished:@; during a drag,
-- @drag end@ is where the pointer is now). See "Actor.Event".
clickPointVar, dragStartVar, dragEndVar :: String
clickPointVar = "[internal] click"
dragStartVar = "[internal] drag start"
dragEndVar = "[internal] drag end"

-- | The keyword a script writes for one of those points, if this is one.
eventPointWord :: String -> Maybe String
eventPointWord n
  | n == clickPointVar = Just "click"
  | n == dragStartVar = Just "drag start"
  | n == dragEndVar = Just "drag end"
  | otherwise = Nothing

ppError :: TCError -> String
ppError = withoutStdlibPrefix . concat .  \case
  Surprise _ thing got (Expected wanted) ->
    ["I expected ", wanted, " here, but ", thing, " is ", got, "."]
  MissingName _ name
    | Just "click" <- eventPointWord name ->
        ["`click` is the point that was clicked, so it's only defined in a tool's \
         \`on click:` (which also handles drags, if the tool has no `on drag:`) \
         \and `on double-click:`."]
    | Just w <- eventPointWord name ->
        ["`", w, "` is where a drag ", if w == "drag start" then "started" else "is now, or ended",
         ", so it's only defined in a tool's `on drag:` and `on drag-finished:`."]
    -- (what only code has: a loop's `stuck` and `iterations`, and the
    -- radii `escapes` and `vanishes` use; names as in
    -- "Language.Value.Builtins", which imports this module)
    | Just w <- lookup name [ ("[internal] stuck", "stuck"), ("[internal] iteration count", "iterations")
                            , ("[internal] escape radius", "escapes"), ("[internal] vanishing radius", "vanishes") ] ->
        ["`", w, "` cannot be used here."]
    | name == "_" ->
        ["`_` stands for a part of a tuple that isn't wanted, as in `(a, _) := t`, so it \
         \has no value to use."]
    | otherwise -> ["No variable named ", name, " is defined here."]
  MissingFunction _ name ->
    ["No function named ", name, " is defined here."]
  MissingCode _ name ->
    ["No code named ", name, " is defined here. (Code to run is defined with `define ", name, ":`.)"]
  AlreadyDefined _ name ->
    ["The variable ", name, " is already defined, and would be re-defined here."]
  BadConversion _ ty (Expected ety) ->
    ["Conversion to ", an ty, " was used here, but ", an ety, " was expected."]
  Advice _ advice -> [advice]
  DiffNotImplemented _ name  -> ["The derivative of this function with respect to ", name, " is not implemented."]
  DiffInputMustBeVariable _  -> ["A derivative must be taken with respect to a real or complex variable."]
  Internal e ->
    ["INTERNAL ERROR, please report at ",
      "https://github.com/matt-noonan/FractalStream/issues:\n",
      ppError e]

advise :: MonadError TCError m => SourceRange -> String -> m a
advise sr = throwError . Advice sr

data DeclaredVar name ty env where
  DeclaredVar :: forall name ty env
               . (NotPresent name env, KnownType ty, KnownSymbol name)
              => NameIsAbsent name env
              -> EnvironmentProxy ( '(name, ty) ': env )
              -> DeclaredVar name ty env

declareVar :: forall name ty env m
            . (KnownSymbol name, KnownType ty, MonadError TCError m)
           => SourceRange
           -> Proxy name
           -> TypeProxy ty
           -> EnvironmentProxy env
           -> m (DeclaredVar name ty env)
declareVar sr name ty env = case lookupEnv' name env of
  Absent' pf -> pure $
    withKnownType ty $ recallIsAbsent pf $ DeclaredVar pf (declare ty env)
  Found'{} -> throwError (AlreadyDefined sr (symbolVal name))

data FoundVar name env where
  FoundVar :: forall name ty env
            . (KnownType ty, KnownSymbol name)
           => TypeProxy ty
           -> NameIsPresent name ty env
           -> FoundVar name env

findVar :: forall name env m
         . (KnownSymbol name, MonadError TCError m)
        => SourceRange
        -> Proxy name
        -> EnvironmentProxy env
        -> m (FoundVar name env)
findVar sr name env = case lookupEnv' name env of
  Found' ty pf -> withKnownType ty $ pure (FoundVar ty pf)
  Absent'{} -> throwError (MissingName sr (symbolVal name))

findVarAtType :: forall name ty env m
         . (KnownSymbol name, MonadError TCError m)
        => SourceRange
        -> Proxy name
        -> TypeProxy ty
        -> EnvironmentProxy env
        -> m (NameIsPresent name ty env)
findVarAtType sr name ty env = case lookupEnv name ty env of
  Found pf -> pure pf
  Absent{} -> throwError (MissingName sr (symbolVal name))
  WrongType ty' -> withKnownType ty $
    throwError (Surprise sr (symbolVal name) (an ty') (Expected $ an ty))

-- | What to say about a call to a function with a body in a value that
-- isn't part of a script's code, like a configuration value's default,
-- where only a single value can be worked out (see
-- "Language.Code.FunctionBlocks").
blockFunctionCallAdvice :: String -> String
blockFunctionCallAdvice f =
  "`" ++ f ++ "` is a function with a body, so it can only be called in a script's code, \
  \not in a value like this one."
