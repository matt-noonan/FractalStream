{-# language OverloadedStrings #-}
module Actor.Ensemble
  ( Ensemble(..)
  , NamedScenario(..)
  , parseEnsembleFromFile
  , parseEnsembleFromBytes
  , LoadedProject(..)
  , loadProjectFile
  , loadProjectBytes
  , projectArchive
  , projectYaml
  , projectFileName
  , readProjectMetadata
  , checkProjectBytes
  , buildEnsembleFromScript
  , buildEnsembleWithColorizers
  , checkScript
  , checkScriptWithColorizers
  , ViewerColorizer(..)
  , Colorizer(..)
  , encodeEnsemble
  , encodeEnsembleWith
  , projectStateKeys
  , withProjectKeys
  , rewriteProjectFile
  , projectScript
  , carryOverProjectState
  , FieldOwner(..)
  , ensembleFields
  , changedValues
  , applySavedValues
  , resetValues
  , watchValues
  , ensembleTables
  , formatScriptError
  , ensembleCommonDefs
  , runEnsemble
  , prepareEnsemble
  , showEnsemble
  , PreparedEnsemble

  , contextValuesChanged
  , layoutToArgs
  , buildToolContext

  , BadEnsemble(..)


  ) where

import FractalStream.Quoted (quoted)
import FractalStream.Prelude

import Data.DynamicValue
import Actor.UI
import Actor.Configuration
import Actor.Layout
import Actor.Event
import Actor.Tool (Tool(..), ToolInfo(..))
import Actor.Viewer
import FractalStream.Backends (BackendId(..), backendPreference, compilesBehind, normalizeOrder)
import Task.Later (laterHere, laterBehind, awaitUntil)
import Actor.Viewer.Complex
import Actor.Viewer.Sphere
import Actor.Viewer.Disk
import Actor.Viewer.Group
import Actor.Metadata
import Actor.SavedValues
import Actor.SavedTables (SavedTables, EncodedTables, encodedTables, EncodedTable(..), readSavedTables, writeSavedTables, applySavedTables)
import Data.Zip (isZip, readZip, writeZip, Packing(..))
import qualified Data.ByteString.Lazy as BL
import System.FilePath (takeExtension, dropExtension)
import Actor.Script
import Actor.Colorizer (ViewerColorizer(..), Colorizer(..), Colorized(..), applyColorizers)
import Actor.Autocolor
import Language.Environment
import Language.Value hiding (Join)
import Language.Value.Parser
import Language.Value.Typecheck
  (InternalVanishingRadius, InternalEscapeRadius,
   InternalIterations, InternalStuck, InternalIterationLimit)
import Language.Value.Typing (strictTypeEnv, surfaceTypeMarker)
import Language.Code.Projective (lowerValueAt, showFieldValue)
import Language.Typecheck (TC(..), ppError)
import Language.Code (Code, letInEnv)
import Language.Code.Syntax (Stmt(..), StmtF(SBlock, SDecl, SFun, SFunction, SProc))
import Language.Code.Parser (noCommonDefs, ParsedCode, CommonDefs(..), withUsedCommon)
import Language.Code.Typecheck.Functions (FunDef(..), expandCalls)
import qualified Data.Set as Set
import Language.Value.Builtins (viewKindName, viewPixelSizeName, viewMobiusNames, internalVanishingRadius)
import Language.Code.Typecheck (hyperbolicToolName, runExpandedCodeFor)
import Language.Code.Hoist (Split(..))
import Language.Parser.SourceRange
import Language.Parser (parse)
import Language.Parser.Tokenizer (tokenize)
import Language.Value.Syntax (Syn(..), ExprF(ELet, ECast, EVar))
import Data.Color (black, grey)

import Data.Aeson (Value(..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as Key
import qualified Data.Yaml as YAML
import Data.YamlUnicode (encodeYaml, encodePrettyYaml)
import qualified Data.Yaml.Pretty as YAMLPretty
import Data.List (elemIndex)
import Data.Ord (comparing)
import qualified Data.Text as Text
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.UTF8 as UTF8
import qualified Data.Map as Map
import qualified GHC.TypeNats as TN
import Language.Table (emptyTable, freezeTable, Table(..))
import Data.List (nub, (\\), tails)
import Data.Char (toLower, toUpper)
import Data.Typeable (Typeable)

import Language.Code (usedVarsInCode)
import Language.Value.Evaluator (evaluate, evaluateInContext, HaskellValue)
import Actor.Viewer.Lattice (Lattice(..), LatticeSpec(..), latticeSpec, latticeFoldCode, foldLatticePoint, tiledValueName, fundamentalDomainShade, latticeMoved)

import Control.Exception (Exception, IOException, SomeException, SomeAsyncException, fromException, displayException, throwIO, try)
import System.IO (fixIO, hPutStrLn, stderr)
import Control.Concurrent.MVar (newMVar, modifyMVar, modifyMVar_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.ForeignPtr (ForeignPtr)
import System.IO.Unsafe (unsafePerformIO)
import Language.Draw (DrawSink(..))

import Data.Codec

data BadEnsemble = BadEnsemble String deriving Show
instance Exception BadEnsemble


-- | A named, headless-runnable sequence of commands, embedded directly in
-- a project file under a top-level @scenarios:@ list -- e.g. so a CI run
-- can do @fsrun scenario --project project.fs --name NAME@ instead of
-- pointing at a separate commands file. The commands themselves are kept
-- as raw text here: the scenario language's parser
-- (@Scenario.parseScenario@) lives in @fractalstream-ui-headless@, not
-- here, since it's specific to that frontend, not a thing every consumer
-- of an 'Ensemble' needs to know about.
data NamedScenario = NamedScenario
  { nsName     :: Variable String
  , nsCommands :: Variable String
  }

instance Codec NamedScenario where
  codec = do
    name     <-nsName-<     key "name"
    commands <-nsCommands-< key "commands"
    build NamedScenario name commands

data Ensemble = Ensemble
  { ensembleConfiguration :: Variable (Maybe Configuration)
  , ensembleViewers       :: Variable [ComplexViewer]
  , ensembleScenarios     :: Variable [NamedScenario]
  , ensembleSourceScript  :: Variable String
    -- ^ The raw text of this ensemble's unified @script:@. A frontend's
    -- save path uses this to write the script straight back out,
    -- verbatim. Briefly holds a placeholder empty string between
    -- 'buildWithValidTargets' constructing the 'Ensemble' and
    -- 'buildEnsembleFromScript' (its only caller) setting the real
    -- text right after -- never observable outside this module.
  , ensembleValueDefaults :: Variable (Map.Map (FieldOwner, String) (String, Maybe String))
    -- ^ Each configuration field's value just after the project was
    -- built from its script (as 'fieldText', and as 'fieldCanonical'):
    -- what 'changedValues' compares against, and 'resetValues' goes
    -- back to.
  , ensembleBuilt :: Bool
    -- ^ 'False' for a project whose script didn't build
    -- ('loadProjectBytes'): it has the script's text and the project
    -- file's other keys, but no configuration or viewers yet, so its
    -- window layout and configuration values can't be read from it
    -- (only kept as the file had them) until a fixed script is built.
  , ensembleMetadata :: Variable ProjectMetadata
    -- ^ The project file's @metadata:@: title, description, preview.
  , ensembleColorizerChoices :: Variable (Map.Map String String)
    -- ^ The colorizers chosen interactively, by viewer title (the
    -- project file's @colorizers:@ key), overriding the viewers'
    -- defaults. See "Actor.Colorizer". These are what the project was
    -- built with: changing them means building it again
    -- ('buildEnsembleWithColorizers').
  , ensembleViewerColorizers :: Map.Map String ViewerColorizer
    -- ^ How each viewer is colorized, by title: by which colorizer, and
    -- by which one without an interactive choice.
  , ensembleAvailableColorizers :: [Colorizer]
    -- ^ The colorizers the project's viewers can use: the script's own
    -- (from its @\@colorizer@ stanzas), then the built-in ones.
  , ensembleAutocolor :: Variable AutocolorState
    -- ^ The project's autocolor tables (the project file's @autocolor:@
    -- key; see "Actor.Autocolor"), which a rebuilt project takes over
    -- ('carryOverProjectState').
  , ensembleFrontendProperties :: Variable (KM.KeyMap Aeson.Value)
    -- ^ Every top-level key of the project file other than @script:@,
    -- @scenarios:@, @metadata:@, and @colorizers:@, kept verbatim so that 'encodeEnsemble' writes
    -- it back out. These hold state belonging to a particular
    -- frontend rather than to the script itself -- e.g. the wx UI's
    -- window geometry and current views, under @wx-properties:@ --
    -- which the core never interprets: each frontend reads and
    -- replaces its own key.
  , ensembleSavedTables :: Variable SavedTables
    -- ^ The tables the project file was saved with (its @manifest:@,
    -- from its @.fsz@ archive: see "Actor.SavedTables"), until a
    -- frontend puts them in place ('applySavedTables', then empties
    -- this, so their data can go); and, when it's saved, the tables to
    -- save with it ('encodeEnsemble'). A project whose script doesn't
    -- build keeps them, to save them as its file had them.
  , ensembleTableEncodings :: Variable EncodedTables
    -- ^ The files of those that were in an encoding only for reading, to
    -- save them in, if they haven't changed.
  }

contextValuesChanged :: SomeContext DynamicValue -> Dynamic ()
contextValuesChanged (SomeContext ctx0) = go ctx0
  where
    go :: forall env. Context DynamicValue env -> Dynamic ()
    go = \case
      Bind _ _ v ctx' -> (<>) <$> (const () <$> v) <*> go ctx'
      EmptyContext    -> pure ()

-- | The full variable context a tool's event handlers see: its own
-- @configuration:@ panel's variables (if it has one) combined with the
-- ensemble-wide context, matching what every frontend needs to build
-- before calling a 'Viewer''s @vBuildToolHandler@. Shared by
-- @fractalstream-ui-wx@ and @fractalstream-ui-headless@ so the two
-- frontends can't silently drift on how a tool's context is assembled.
buildToolContext :: SomeContext EventArgument_
                  -> Maybe Configuration
                  -> IO (Either String (SomeContext EventArgument_))
buildToolContext ensembleCtx = \case
  Nothing -> pure (Right ensembleCtx)
  Just tcfg -> do
    toolContext0 <- layoutToArgs (coContents tcfg)
    pure $ case toolContext0 <> SomeContext' (Right ensembleCtx) of
      SomeContext' e -> e

-- | Load an 'Ensemble' from a project file. Reports a missing\/unreadable
-- file the same way every other failure here is reported (as a 'Left'),
-- rather than letting 'BS.readFile' throw an uncaught 'IOException' --
-- the project path comes from user input (an open dialog, a CLI
-- argument, ...), so a bad path is an ordinary, expected failure here,
-- not a programming error.
parseEnsembleFromFile :: FilePath -> IO (Either String Ensemble)
parseEnsembleFromFile path = try (BS.readFile path) >>= \case
  Left (e :: IOException) -> pure (Left ("could not read " ++ quoted path ++ ": " ++ show e))
  Right contents -> do
    BS.length contents `seq` pure ()
    parseEnsembleFromBytes path contents

-- | Load an 'Ensemble' from a project file's contents, which needn't
-- have come from a file on disk at all (e.g. a project embedded in the
-- app itself). @path@ says where they came from, in messages.
parseEnsembleFromBytes :: String -> ByteString -> IO (Either String Ensemble)
parseEnsembleFromBytes path contents = loadProjectBytes path contents <&> \case
  Left err -> Left err
  Right (Built ens) -> Right ens
  Right (BrokenScript _ err) -> Left err

-- | A project file, as loaded: either built and ready to run, or, if its
-- script doesn't build, as much of it as can be had without its script
-- (see 'ensembleBuilt'), along with what's wrong with the script -- so
-- that a frontend can still offer to fix it.
data LoadedProject
  = Built Ensemble
  | BrokenScript Ensemble String

-- | Load a project file, like 'loadProjectBytes'.
loadProjectFile :: FilePath -> IO (Either String LoadedProject)
loadProjectFile path = try (BS.readFile path) >>= \case
  Left (e :: IOException) -> pure (Left ("could not read " ++ quoted path ++ ": " ++ show e))
  Right contents -> do
    BS.length contents `seq` pure ()
    loadProjectBytes path contents

-- | Load a project file's contents (@path@ says where they came from, in
-- messages). Only a file that can't be read as a project at all is an
-- error ('Left'); one whose script doesn't build is a 'BrokenScript'.
loadProjectBytes :: String -> ByteString -> IO (Either String LoadedProject)
loadProjectBytes path bytes = case projectArchive bytes of
 Left err -> pure (Left (quoted path ++ " " ++ err))
 Right (contents, files) ->
  -- A project's whole text lives under one top-level `script:` key
  -- (the unified @setup@/@config@/@viewer@/@tool@ script format --
  -- the older classic `setup:`/`configuration:`/`viewer(s):` shape
  -- is no longer supported).
  case decodeProjectYaml contents of
    Right (Object o) | Left err <- checkFormat o -> pure (Left (quoted path ++ " " ++ err))
    Right (Object o) | Just (String scriptText) <- KM.lookup "script" o -> do
      let src = Text.unpack scriptText
      choices <- readColorizerChoices path o
      built <- buildEnsembleWithColorizers choices src
      (ens, loaded) <- case built of
        Right ens -> pure (ens, Built ens)
        Left err -> do
          ens <- scriptOnlyEnsemble src choices
          pure (ens, BrokenScript ens (formatScriptError src err))
      setValue' (ensembleFrontendProperties ens)
        (foldr KM.delete o coreKeys)
      -- Its tables, from its archive, as its manifest describes them.
      let manifest = case KM.lookup "manifest" o of { Just (Object m) -> m; _ -> KM.empty }
          (saved, tableWarnings) = readSavedTables manifest files
      forM_ tableWarnings $ \w -> hPutStrLn stderr ("warning: " ++ quoted path ++ ": " ++ w)
      when (KM.member "tables" o) $
        hPutStrLn stderr ("warning: " ++ quoted path ++ ": ignoring its `tables:`: a project's tables "
                          ++ "should be stored in a .fsz archive.")
      setValue' (ensembleSavedTables ens) saved
      -- (worked out now, so that their data needn't be kept for it)
      let encodings = encodedTables saved
      forM_ encodings (\e -> enSha256 e `seq` pure ())
      setValue' (ensembleTableEncodings ens) encodings
      -- An unreadable `autocolor:` only costs its colors, which will be
      -- given out again as they're needed.
      forM_ (KM.lookup "autocolor" o) $ \v -> do
        st <- getDynamic (ensembleAutocolor ens)
        readAutocolorState st v >>= \case
          Right () -> pure ()
          Left err -> hPutStrLn stderr ("warning: " ++ quoted path ++ ": ignoring `autocolor:`: " ++ err)
      attachMetadata path o ens >>= \case
        Left err -> pure (Left err)
        Right () -> attachScenarios o ens <&> fmap (const loaded)
    Right _  -> pure (Left (quoted path ++ " doesn't have a top-level `script:` key -- \
                             \this file isn't in a format FractalStream can open"))
    Left _   -> pure (Left (quoted path ++ " isn't a valid FractalStream project"))

-- | The top-level keys of a project file that the core reads itself;
-- the rest belong to frontends ('ensembleFrontendProperties').
coreKeys :: [KM.Key]
coreKeys = ["format", "script", "scenarios", "metadata", "colorizers", "autocolor", "manifest", "tables"]

-- | A project file's YAML, and the other files with it: a @.fsz@
-- archive's @project.fs@ and the rest of its files (see PROJECT_FILES.md),
-- or a plain @.fs@ file, with no others. (Or why the archive can't be
-- read.)
projectArchive :: ByteString -> Either String (ByteString, Map.Map FilePath BL.ByteString)
projectArchive bytes
  | isZip bytes = do
      entries <- left ("isn't a readable project archive: " ++) (readZip bytes)
      case lookup "project.fs" entries of
        Nothing -> Left "is an archive without a project.fs"
        Just yaml -> Right (BL.toStrict yaml, Map.fromList (filter ((/= "project.fs") . fst) entries))
  | otherwise = Right (bytes, Map.empty)

-- | A project file's YAML (from its archive, if it's a @.fsz@).
projectYaml :: ByteString -> Either String ByteString
projectYaml = fmap fst . projectArchive

-- | The project format this version of FractalStream reads and writes
-- (a project file's @format:@ key; see PROJECT_FILES.md). It changes
-- only when a project file's meaning does: its script's language, or its
-- keys. A file without the key is format 1.
projectFormat :: Int
projectFormat = 1

-- | A project file's YAML, decoded.
decodeProjectYaml :: ByteString -> Either YAML.ParseException Aeson.Value
decodeProjectYaml = YAML.decodeEither'

-- | That a project file's @format:@ key (if it has one) is a format this
-- version of FractalStream reads. (What's wrong if not, to follow the
-- file's name in a message.)
checkFormat :: KM.KeyMap Aeson.Value -> Either String ()
checkFormat o = case KM.lookup "format" o of
  Nothing -> Right ()
  Just (Number n) | n == fromIntegral projectFormat -> Right ()
                  | n > fromIntegral projectFormat, n == fromInteger (round n) ->
      Left ("was saved by a newer version of FractalStream (its project format is "
            ++ show (round n :: Integer) ++ ", and this version reads format "
            ++ show projectFormat ++ ")")
  Just v -> Left ("has a `format:` of " ++ yamlText v ++ ", which isn't a project format "
                  ++ "(this version of FractalStream reads format " ++ show projectFormat ++ ")")
  where
    yamlText = UTF8.toString . BS.takeWhile (/= 10) . encodeYaml

-- | A project file's top-level keys, from its contents (in an archive or
-- not), if it's a project in a format this version reads.
projectKeys :: ByteString -> Either String (KM.KeyMap Aeson.Value)
projectKeys contents = case projectYaml contents >>= left show . decodeProjectYaml of
  Left err -> Left ("isn't valid YAML: " ++ err)
  Right (Object o) -> o <$ checkFormat o
  Right _ -> Left "isn't a FractalStream project"

-- | The line a saved project file starts with: its format.
formatKey :: ByteString
formatKey = UTF8.fromString ("format: " ++ show projectFormat ++ "\n")

-- | A project file's @colorizers:@ key: the colorizer chosen for each
-- viewer, by title. Anything unreadable in it is a warning (on stderr),
-- and ignored, as for a choice that names a colorizer this version of
-- FractalStream doesn't have.
readColorizerChoices :: FilePath -> KM.KeyMap Aeson.Value -> IO (Map.Map String String)
readColorizerChoices path o = case KM.lookup "colorizers" o of
  Nothing -> pure Map.empty
  Just (Object m) -> fmap (Map.fromList . catMaybes) . forM (KM.toList m) $ \case
    (k, String v) -> pure (Just (Text.unpack (Key.toText k), Text.unpack v))
    (k, _) -> Nothing <$ warn ("ignoring the colorizer for the viewer "
                                ++ show (Key.toText k) ++ ", which isn't text")
  Just _ -> Map.empty <$ warn "ignoring `colorizers:`, which should map viewer titles to colorizers"
  where
    warn w = hPutStrLn stderr ("warning: " ++ quoted path ++ ": " ++ w)

-- | A project with just a script's text, and nothing built from it (see
-- 'ensembleBuilt').
scriptOnlyEnsemble :: String -> Map.Map String String -> IO Ensemble
scriptOnlyEnsemble src choices =
  Ensemble <$> newVariable Nothing <*> newVariable [] <*> newVariable []
           <*> newVariable src <*> newVariable Map.empty <*> pure False
           <*> newVariable noMetadata <*> newVariable choices <*> pure Map.empty
           <*> pure [] <*> (newAutocolorState >>= newVariable) <*> newVariable KM.empty
           <*> newVariable Map.empty <*> newVariable Map.empty

-- | A unified-script project can still carry a sibling top-level
-- `scenarios:` key. Reading it has nothing to do with the unified-script
-- grammar or the scenario *command* language (that parser lives in
-- fractalstream-ui-headless, not here) -- 'NamedScenario' only ever holds
-- a scenario's name and command text as opaque strings, exactly like the
-- classic YAML path already does, so it's just another key to read off
-- the same decoded document.
attachScenarios :: KM.KeyMap Aeson.Value -> Ensemble -> IO (Either String Ensemble)
attachScenarios o ens = case KM.lookup "scenarios" o of
  Nothing -> pure (Right ens)
  Just scenariosValue -> deserializeValue scenariosValue >>= \case
    Left err -> pure (Left ("could not read `scenarios:`: " ++ err))
    Right scenarios -> do
      setValue' (ensembleScenarios ens) scenarios
      pure (Right ens)

-- | Check a project file's contents without building the project: that
-- it's a project at all, and that its script reads and type-checks
-- ('checkScript'). For saying what's wrong with a project before anyone
-- tries to open it. The error, when there is one, shows where in the
-- script it is, as 'formatScriptError' does.
checkProjectBytes :: ByteString -> Either String ()
checkProjectBytes contents = case projectKeys contents of
  Left err -> Left err
  Right o | Just (String scriptText) <- KM.lookup "script" o ->
    let src = Text.unpack scriptText
    in left (formatScriptError src) (checkScript src)
  Right _ -> Left "doesn't have a top-level `script:` key"

-- | Just a project file's metadata, without building the project --

-- for showing what a project is about (in a library of them, say)
-- without the cost of compiling its script. A project without a
-- @metadata:@ key has empty metadata.
readProjectMetadata :: ByteString -> Either String ProjectMetadata
readProjectMetadata contents = projectKeys contents >>= \o -> case KM.lookup "metadata" o of
  Nothing -> Right noMetadata
  Just v -> fst <$> readMetadata v

-- | A project's @metadata:@ key, if it has one. A preview that has to

-- be ignored is reported on stderr, but doesn't stop the project from
-- opening.
attachMetadata :: FilePath -> KM.KeyMap Aeson.Value -> Ensemble -> IO (Either String ())
attachMetadata path o ens = case KM.lookup "metadata" o of
  Nothing -> pure (Right ())
  Just v -> case readMetadata v of
    Left err -> pure (Left ("could not read `metadata:`: " ++ err))
    Right (md, warnings) -> do
      forM_ warnings $ \w -> hPutStrLn stderr ("warning: " ++ quoted path ++ ": " ++ w)
      setValue' (ensembleMetadata ens) md
      pure (Right ())

-- | Copy everything about a project that doesn't come from its script
-- -- its scenarios, metadata, frontends' own keys, and the configuration
-- values that differ from the old script's defaults -- from one
-- 'Ensemble' to another, for when the project is rebuilt from an edited
-- script, so that rebuilding (or saving the rebuilt project) doesn't
-- lose them. A value the edited script no longer has a place for is
-- dropped; a value that was still its default follows the edited
-- script's default. Tables carry over too, by name and type.
carryOverProjectState :: Ensemble -> Ensemble -> IO ()
carryOverProjectState from to = do
  setValue' (ensembleScenarios to) =<< getDynamic (ensembleScenarios from)
  setValue' (ensembleMetadata to) =<< getDynamic (ensembleMetadata from)
  setValue' (ensembleFrontendProperties to) =<< getDynamic (ensembleFrontendProperties from)
  setValue' (ensembleAutocolor to) =<< getDynamic (ensembleAutocolor from)
  setValue' (ensembleTableEncodings to) =<< getDynamic (ensembleTableEncodings from)
  -- A table the edited script still declares, with the same name and
  -- type, keeps what it holds. (Tables have no field, so the values
  -- carried over below don't include them.)
  oldTables <- ensembleTables from
  newTables <- ensembleTables to
  forM_ newTables $ \(name, ty, var) ->
    forM_ [ old | (name', ty', old) <- oldTables, name' == name, ty' == ty ] $ \old ->
      getDynamic (dyn old) >>= setValue' var
  -- A project whose script hadn't built has no values of its own to
  -- carry over, only the ones its file was saved with: those are the
  -- ones to put in place, now that there's somewhere to put them.
  -- (and the same for its tables)
  if ensembleBuilt from
    then void (changedValues from >>= applySavedValues to)
    else getDynamic (ensembleFrontendProperties from) >>= \props -> do
      either (const (pure ())) (void . applySavedValues to) (readSavedValues props)
      saved <- getDynamic (ensembleSavedTables from)
      void (applySavedTables newTables saved)


-- | Which configuration panel a field is in: the project's own, or one
-- of its tools' (by viewer title, then tool name).
data FieldOwner = ProjectConfig | ToolConfig String String
  deriving (Eq, Ord, Show)

-- | Every configuration field in a project, with where it is.
ensembleFields :: Ensemble -> IO [(FieldOwner, Field)]
ensembleFields Ensemble{..} = do
  own <- getDynamic ensembleConfiguration >>= maybe (pure []) (layoutFields . coContents)
  viewers <- getDynamic ensembleViewers
  tools <- fmap concat . forM viewers $ \cv -> do
    title <- fromRight "" <$> getDynamic (dyn (cvTitle cv))
    fmap concat . mapM (\t -> do
      name <- getDynamic (source (tiName (toolInfo t)))
      getDynamic (toolConfig t) >>= \case
        Nothing -> pure []
        Just cfg -> map (ToolConfig title name,) <$> layoutFields (coContents cfg))
      =<< getDynamic (cvTools cv)
  pure (map (ProjectConfig,) own ++ tools)

-- | The configuration values that differ from the project script's
-- defaults (by value, not just as written: @1/2@ is the same as @0.5@).
changedValues :: Ensemble -> IO SavedValues
changedValues ens = do
  defaults <- getDynamic (ensembleValueDefaults ens)
  fields <- ensembleFields ens
  changed <- fmap catMaybes . forM fields $ \(owner, f) -> do
    canonical <- fieldCanonical f
    if Just canonical == fmap snd (Map.lookup (owner, fieldName f) defaults)
      then pure Nothing
      else Just . (owner, fieldName f,) <$> fieldText f
  pure SavedValues
    { svConfig = Map.fromList [ (n, t) | (ProjectConfig, n, t) <- changed ]
    , svTools = Map.fromListWith (Map.unionWith Map.union)
        [ (viewer, Map.singleton tool (Map.singleton n t))
        | (ToolConfig viewer tool, n, t) <- changed ]
    }

-- | Put saved configuration values back into a project's fields,
-- returning a warning for each one that couldn't be (because the
-- project no longer has that variable, or the value no longer fits it).
applySavedValues :: Ensemble -> SavedValues -> IO [String]
applySavedValues ens SavedValues{..} = do
  fields <- Map.fromList . map (\(owner, f) -> ((owner, fieldName f), f)) <$> ensembleFields ens
  let saved = [ (ProjectConfig, n, t) | (n, t) <- Map.toList svConfig ]
           ++ [ (ToolConfig viewer tool, n, t)
              | (viewer, tools) <- Map.toList svTools
              , (tool, values) <- Map.toList tools
              , (n, t) <- Map.toList values ]
      describeField owner n = case owner of
        ProjectConfig -> "`" ++ n ++ "`"
        ToolConfig viewer tool -> "`" ++ n ++ "` (of the " ++ show tool
                                  ++ " tool, in " ++ show viewer ++ ")"
  fmap catMaybes . forM saved $ \(owner, n, t) -> case Map.lookup (owner, n) fields of
    Nothing -> pure (Just ("ignoring a saved value for " ++ describeField owner n
                           ++ ", which the project no longer has"))
    Just f -> setFieldText f t <&> \case
      Right () -> Nothing
      Left err -> Just ("ignoring the saved value of " ++ describeField owner n
                        ++ ", " ++ show t ++ ": " ++ err)

-- | Put every configuration field back to its default from the script.
resetValues :: Ensemble -> IO ()
resetValues ens = do
  defaults <- getDynamic (ensembleValueDefaults ens)
  fields <- ensembleFields ens
  forM_ fields $ \(owner, f) ->
    forM_ (Map.lookup (owner, fieldName f) defaults) $ \(txt, _) ->
      void (setFieldText f txt)

-- | Run an action whenever any configuration value changes, or a table
-- does; returns an action that stops it.
watchValues :: Ensemble -> IO () -> IO (IO ())
watchValues ens k = do
  fields <- ensembleFields ens
  stops <- mapM (\(_, f) -> watchField f k) fields
  tables <- ensembleTables ens
  tableStops <- mapM (\(_, _, var) -> watchDynamic var (const k)) tables
  pure (sequence_ stops >> sequence_ tableStops)

-- | The tables a project declares (in its own configuration): their
-- names, types, and values.
ensembleTables :: Ensemble -> IO [(String, SomeType, Variable Table)]
ensembleTables ens = getDynamic (ensembleConfiguration ens)
  >>= maybe (pure []) (layoutTables . coContents)


-- | Serialize an 'Ensemble' back to project-file bytes: its own
-- unified-script text, verbatim, under a @script:@ key (alongside a
-- @scenarios:@ key if there are any, its @metadata:@ if it has any,
-- and any frontend-specific keys from 'ensembleFrontendProperties').
-- Every frontend's save path
-- should go through this rather than hand-rolling the YAML itself.
encodeEnsemble :: Ensemble -> IO ByteString
encodeEnsemble = encodeEnsembleWith Deflated

-- | 'encodeEnsemble', with an archive's entries packed as given: the web
-- app's are 'Stored', for its page to compress (see @web/src/archive.ts@).
encodeEnsembleWith :: Packing -> Ensemble -> IO ByteString
encodeEnsembleWith packing ens = do
  scriptText <- getDynamic (ensembleSourceScript ens)
  scenarios <- getDynamic (ensembleScenarios ens)
  frontendProperties <- getDynamic (ensembleFrontendProperties ens)
  metadataKV <- maybe [] (\v -> [("metadata", v)]) . writeMetadata
                <$> getDynamic (ensembleMetadata ens)
  choices <- getDynamic (ensembleColorizerChoices ens)
  let colorizersKV = [ ("colorizers", Aeson.toJSON choices) | not (Map.null choices) ]
  autocolorKV <- maybe [] (\v -> [("autocolor", v)])
                 <$> (getDynamic (ensembleAutocolor ens) >>= writeAutocolorState)
  scenariosKV <- if null scenarios
    then pure []
    else (\v -> [("scenarios", v)]) <$> encodeValue scenarios
  tables <- getDynamic (ensembleSavedTables ens)
  encodings <- getDynamic (ensembleTableEncodings ens)
  let (manifest, files) = writeSavedTables encodings tables
      manifestKV = [ ("manifest", manifest) | not (Map.null tables) ]
      rest = KM.union (KM.fromList (metadataKV ++ colorizersKV ++ autocolorKV ++ scenariosKV ++ manifestKV))
                      frontendProperties
      yaml = formatKey <> scriptKey scriptText
             <> (if KM.null rest then mempty
                 else encodePrettyYaml projectYamlConfig (Object rest))
  -- (with tables, an archive of the project's YAML and their files)
  if Map.null tables then pure yaml else
    either fail (pure . BL.toStrict) (writeZip packing (("project.fs", BL.fromStrict yaml) : files))

-- | The name to save a project as: a @.fsz@ if its contents are an
-- archive (it has tables), else a @.fs@, in place of the name's own
-- extension (if it's either).
projectFileName :: FilePath -> ByteString -> FilePath
projectFileName name contents =
  let base = if takeExtension name `elem` [".fs", ".fsz"] then dropExtension name else name
  in base ++ (if isZip contents then ".fsz" else ".fs")

-- | What a project file holds that isn't its script, nor about it (its
-- metadata and scenarios), nor its tables: its values, its frontends'
-- properties (its windows and views), its colorizer choices and its
-- autocolor groups. With a project whose script is known already (from
-- the library), they're all it takes to show it as it was; see
-- 'withProjectKeys'.
projectStateKeys :: ByteString -> Either String (KM.KeyMap Aeson.Value)
projectStateKeys contents = projectKeys contents <&> \o ->
  foldr KM.delete o ["format", "script", "metadata", "scenarios", "manifest", "tables"]

-- | A project file with these keys (from 'projectStateKeys') in place of
-- its own: its script and what's about it stay as they are.
withProjectKeys :: KM.KeyMap Aeson.Value -> ByteString -> Either String ByteString
withProjectKeys keys = rewriteProjectFile id $ \o ->
  KM.union (KM.filterWithKey (\k _ -> k `elem` ["metadata", "scenarios", "manifest"]) o) keys

-- | Just a project file's script.
projectScript :: ByteString -> Either String String
projectScript contents = case projectKeys contents of
  Left err -> Left err
  Right o | Just (String src) <- KM.lookup "script" o -> Right (Text.unpack src)
  Right _ -> Left "doesn't have a top-level `script:` key"

-- | A project file rewritten: its script, and its other keys, changed as
-- given (and written as 'encodeEnsemble' writes them).
rewriteProjectFile :: (String -> String) -> (KM.KeyMap Aeson.Value -> KM.KeyMap Aeson.Value)
                   -> ByteString -> Either String ByteString
rewriteProjectFile script others contents = case projectKeys contents of
  Left err -> Left err
  Right o | Just (String src) <- KM.lookup "script" o ->
    let rest = KM.delete "format" (others (KM.delete "script" o))
    in Right (formatKey <> scriptKey (script (Text.unpack src))
              <> (if KM.null rest then mempty else encodePrettyYaml projectYamlConfig (Object rest)))
  Right _ -> Left "doesn't have a top-level `script:` key"

-- | The project file's @script:@ key, written as a YAML literal block, so
-- that the script reads in the file just as it was written, with exactly
-- its own final newlines and indentation. (The rest of the file goes
-- through 'Data.YamlUnicode', so that characters outside the Basic
-- Multilingual Plane, like 𝑖 or 𝝎, aren't escaped there either.) The
-- encoder still handles the rare script a literal block can't hold at
-- all (a carriage return, say, or other control characters).
scriptKey :: String -> ByteString
scriptKey src
  | null src || any unsuitable src = encodeYaml (Object (KM.singleton "script" (String (Text.pack src))))
  | otherwise = UTF8.fromString $
      "script: |" ++ indentation ++ chomping ++ "\n" ++ concatMap indent ls
  where
    ls = lines src
    unsuitable c = (c < ' ' && c /= '\n' && c /= '\t')
                || c `elem` ['\DEL', '\x85', '\xFEFF', '\x2028', '\x2029']
    -- A literal block keeps exactly one final newline, unless told to
    -- strip it ("-") or keep all of them ("+").
    chomping = case length (takeWhile (== '\n') (reverse src)) of
      0 -> "-"
      1 -> ""
      _ -> "+"
    -- YAML works out a block's indentation from its first line with
    -- anything on it; if that line itself starts with a space (or a line
    -- before it is all spaces), the indentation has to be given instead.
    (blankLines, contentLines) = span (all (== ' ')) ls
    indentation
      | any (not . null) blankLines = "2"
      | (c : _) : _ <- contentLines, c == ' ' || c == '\t' = "2"
      | otherwise = ""
    indent l = (if null l then "" else "  " ++ l) ++ "\n"


-- | Write a project file's keys in an order meant for people reading
-- it: the script first, then what describes it, then everything else;
-- and within those, the more important keys first. Keys not listed
-- here come after the listed ones, alphabetically.
projectYamlConfig :: YAMLPretty.Config
projectYamlConfig = YAMLPretty.setConfCompare (comparing rank) YAMLPretty.defConfig
  where
    -- (saved tables last of all, after even the frontends' keys: they
    -- can be long, and aren't for reading)
    rank k | k == "tables" = (length keyOrder + 1, k)
           | otherwise = (fromMaybe (length keyOrder) (elemIndex k keyOrder), k)
    keyOrder =
      [ "script", "metadata", "colorizers", "autocolor", "scenarios", "values"
      , "title", "description", "preview-commands", "preview"
      , "name", "commands"
      , "config", "tool"
      , "tolerance", "locked", "miss-color", "blend-misses", "next-hue", "entries", "point", "color"
      , "type", "size", "origin", "step", "data"

      , "viewers", "configuration"
      , "x", "y", "width", "height"
      ]


-- | Render a unified-script build error the same way every other
-- source-range-tagged parse\/typecheck error in this codebase is shown:
-- the offending span of the original text, followed by the message.
formatScriptError :: String -> (SourceRange, String) -> String
formatScriptError src (range, msg) = unlines (pp (Indicated range src) ++ [""] ++ [msg])

-- | The definitions a project's @\@common@ stanzas make, for code that
-- isn't part of its script but should see them (a movie's script).
ensembleCommonDefs :: Ensemble -> IO (Either String CommonDefs)
ensembleCommonDefs ens = getDynamic (ensembleSourceScript ens) <&> \src ->
  first (formatScriptError src) (scriptCommonDefs src)

------------------------------------------------------------
-- Unified project script -> Ensemble (Layers 3/4)
--
-- Resolves a parsed script's cross-stanza references (a tool's @for@
-- target, a viewer's @limit=@\/@escape=@\/@vanish=@ attributes naming a
-- config variable) and compiles the result into a real 'Ensemble', built
-- directly out of 'Layout'\/'Configuration'\/'ComplexViewer'\/'Tool'
-- values rather than by round-tripping through YAML text -- so that a
-- viewer's or tool's body code, already parsed once in 'Actor.Script's
-- single Earley pass, is never re-serialized to a string and
-- re-tokenized. Lives here (rather than in a separate module importing
-- 'Actor.Ensemble') because it needs to construct 'Ensemble' values
-- directly.
------------------------------------------------------------

-- | Parse a unified project script and compile it into a runnable
-- 'Ensemble', resolving every cross-stanza reference along the way.
--
-- Every viewer gets its default colorizer; see
-- 'buildEnsembleWithColorizers'.
buildEnsembleFromScript :: String -> IO (Either (SourceRange, String) Ensemble)
buildEnsembleFromScript = buildEnsembleWithColorizers Map.empty

-- | Like 'buildEnsembleFromScript', with the colorizers chosen
-- interactively for some viewers, by title (see "Actor.Colorizer").
-- A choice that can't be used is a warning, on stderr; a choice for a
-- viewer the script doesn't have is dropped.
buildEnsembleWithColorizers :: Map.Map String String -> String
                            -> IO (Either (SourceRange, String) Ensemble)
buildEnsembleWithColorizers choices0 scriptText = case parseColorized choices0 scriptText of
  Left err -> pure (Left err)
  Right Colorized{ colorizedStanzas = stanzas0, colorizedViewers = viewerColorizers
                 , colorizedAvailable = available, colorizedWarnings = warnings } -> do
    forM_ warnings $ \w -> hPutStrLn stderr ("warning: " ++ w)
    let choices       = Map.restrictKeys choices0 (Map.keysSet viewerColorizers)
        stanzas       = fromRight stanzas0 (withImplicitSettings stanzas0)
        configGroups  = [ (t, b) | ConfigStanza t b <- stanzas ]
        viewers       = mapMaybe viewerFields stanzas
        tools         = mapMaybe toolFields stanzas
        viewerTitles  = [ vfTitle v | v <- viewers ]

    -- Type-check every tool up front: building one only stores its
    -- handlers, which would otherwise be checked when the tool is first
    -- used, hiding a broken tool until then.
    let checkTools = do
          _ <- withImplicitSettings stanzas0
          checkTitlesAndTargets viewerTitles tools
          configEnv <- checkConfigGroup configGroups
          forM_ viewers $ \v -> do
            let mine = [ t | t <- tools, toolTargets viewerTitles (vfTitle v) t ]
            checkButtonConditions (vfCommon v) configEnv mine
            checkViewerTools configEnv mine v

    case checkTools of
      Left err -> pure (Left err)
      Right () -> buildWithValidTargets configGroups viewers tools viewerTitles >>= \case
        Left err  -> pure (Left err)
        Right ens0 -> do
          choicesVar <- newVariable choices
          let ens = ens0 { ensembleColorizerChoices = choicesVar
                         , ensembleViewerColorizers = viewerColorizers
                         , ensembleAvailableColorizers = available }
          setValue' (ensembleSourceScript ens) scriptText
          defaults <- ensembleFields ens >>= mapM (\(owner, f) -> do
            txt <- fieldText f
            canonical <- fieldCanonical f
            pure ((owner, fieldName f), (txt, canonical)))
          setValue' (ensembleValueDefaults ens) (Map.fromList defaults)
          pure (Right ens)

-- | A pure, allocation-free check of a unified project script: parses
-- it, validates its cross-stanza references (a duplicate @\@viewer@
-- title, a tool's unresolved @for@ target), validates every
-- @\@config@ declaration's default value against its declared type,
-- and type-checks every @\@viewer@'s own code against the environment
-- its declarations would produce -- all
-- without building any runtime 'Ensemble'. This recovers, purely, the
-- same type errors 'buildEnsembleFromScript' catches: per-declaration
-- type-checking was never actually entangled with allocation in this
-- codebase (every one of 'buildConfigDecl'\/'buildViewerContext'\/
-- 'parseViewerScript's own validation logic is already a plain,
-- non-'IO' function -- allocating a 'Variable' for a checked value is
-- always a separate step after it, done by 'buildConfigDecl' and
-- 'buildComplexViewer' themselves, never inside the checking logic
-- itself); this function just calls that existing pure logic directly
-- instead of going through the 'Layout'\/'Ensemble' machinery built
-- around it, which is what actually requires 'IO'.
--
-- Also checks every @\@tool@'s own code, against the ensemble's
-- @\@config@ environment combined with that tool's own declarations
-- (mirroring 'Actor.Event.buildHandlerWith's own
-- 'Actor.Event.runParsedToolScript' call, also already pure), the same
-- check 'buildEnsembleFromScript' runs before building.
--
-- Checks every viewer with its default colorizer; see
-- 'checkScriptWithColorizers'.
checkScript :: String -> Either (SourceRange, String) ()
checkScript = checkScriptWithColorizers Map.empty

-- | Like 'checkScript', with the colorizers chosen interactively for
-- some viewers, as for 'buildEnsembleWithColorizers'.
checkScriptWithColorizers :: Map.Map String String -> String -> Either (SourceRange, String) ()
checkScriptWithColorizers choices scriptText = do
  stanzas0 <- colorizedStanzas <$> parseColorized choices scriptText
  stanzas <- withImplicitSettings stanzas0
  let configGroups = [ (t, b) | ConfigStanza t b <- stanzas ]
      viewers      = mapMaybe viewerFields stanzas
      tools        = mapMaybe toolFields stanzas
      viewerTitles = [ vfTitle v | v <- viewers ]

  checkTitlesAndTargets viewerTitles tools

  configEnv <- checkConfigGroup configGroups
  checkNoDuplicateNames configEnv

  withEnvFromMap (Map.fromList configEnv) $ \env ->
    forM_ viewers $ \v -> do
      -- (with a lattice, its periods are the configuration's values, and
      -- its fold goes before the viewer's code)
      mlattice <- viewerLattice v
      _ <- viewerTiled v
      forM_ mlattice $ \spec -> withEnvironment env $ forM_ (latticeProblems spec env) (Left . (NoSourceRange,))
      checkViewer configEnv env
        [ t | t <- tools, toolTargets viewerTitles (vfTitle v) t ] (withLatticeFold mlattice v)

-- | Parse a script, and add each viewer's colorizer to it
-- ('applyColorizers').
parseColorized :: Map.Map String String -> String -> Either (SourceRange, String) Colorized
parseColorized choices scriptText = parseScript scriptText >>= applyColorizers choices

-- | Mirrors '<#>'s own duplicate-name rejection -- the same check
-- 'Actor.Layout.layoutContext' hits (via its 'SomeContext'' 'Monoid'
-- instance) when combining multiple @\@config@ stanzas' variables
-- into one context, and 'Actor.Ensemble.buildToolContext' hits when
-- combining a tool's own declarations with the ensemble context.
-- 'Map.fromList' alone would just silently let a later entry win,
-- which is *not* what either of those real paths do.
checkNoDuplicateNames :: [(String, SomeType)] -> Either (SourceRange, String) ()
checkNoDuplicateNames entries = case names \\ nub names of
  (d:_) -> Left (NoSourceRange, d ++ " is defined twice.")
  []    -> Right ()
  where names = map fst entries

-- | Validate every declaration in a group of @\@config@ stanzas, and
-- extract the environment entry each contributes. The allocation-free
-- counterpart of 'buildMaybeConfiguration' feeding
-- 'Actor.Layout.layoutContext'.
checkConfigGroup :: [(String, [ConfigStmt])]
                  -> Either (SourceRange, String) [(String, SomeType)]
checkConfigGroup = checkConfigStmts . concatMap snd

checkConfigStmts :: [ConfigStmt] -> Either (SourceRange, String) [(String, SomeType)]
checkConfigStmts = fmap concat . traverse checkConfigStmt

checkConfigStmt :: ConfigStmt -> Either (SourceRange, String) [(String, SomeType)]
checkConfigStmt = \case
  ConfigText{}     -> Right []
  ConfigButton{}   -> Right []
  ConfigWidget{}   -> Right []
  ConfigRow stmts' -> checkConfigStmts stmts'
  ConfigTabs tabs  -> checkConfigStmts (concatMap snd tabs)
  ConfigDecl{..}    -> do
    checkConfigDecl cdRange cdName cdType cdPoint cdDefault cdChoices
    pure ((cdName, cdType) : pointMarker cdName cdPoint)
  ConfigTable _ name ty -> Right [(name, ty)]

-- | The pure, allocation-free counterpart of 'buildConfigDecl': the
-- exact same validation (a field's default against its declared type,
-- or a choice index against its list of choices), minus every
-- subsequent 'newVariable' call -- those build a 'Layout' for display
-- and don't change whether this declaration is valid. Keep this in
-- sync with 'buildConfigDecl' (the test suite cross-checks 'checkScript'
-- and 'buildEnsembleFromScript' reject the same scripts, to catch
-- drift between them).
checkConfigDecl :: SourceRange -> String -> SomeType -> Maybe FSType -> ParsedValue
                -> Maybe [String]
                -> Either (SourceRange, String) ()
checkConfigDecl sr name (SomeType ty) mpoint defaultValue mchoices = withKnownType ty $
  let evalDefault = case fieldValueAt mpoint defaultValue ty of
        TC (Left err) -> Left (sr, "The default value for `" ++ name ++
                                    "` doesn't match its declared type: " ++ ppError err)
        TC (Right v)  -> Right (evaluateInContext EmptyContext v)

  in case (ty, mchoices) of
       (IntegerType, Just choices) -> evalDefault >>= \ix ->
         if ix < 0 || ix >= fromIntegral (length choices)
         then Left (sr, "The choice index " ++ show ix ++ " for `" ++ name ++
                         "` is out of range (there " ++
                         (if length choices == 1 then "is 1 choice" else
                          "are " ++ show (length choices) ++ " choices") ++ ").")
         else Right ()
       _ -> evalDefault >> Right ()

-- | The pure, allocation-free counterpart of 'buildComplexViewer's own
-- type-check of a viewer's code (mirroring its internal @runBuild@
-- exactly, down to the @INTERNAL ERROR@ case -- see 'buildComplexViewer'
-- for why it can't happen in practice), then its own targeting tools'
-- code too (mirroring 'buildComplexViewer's own @toolLimits@\/
-- 'ComplexCoordinate' computation, passed to 'buildTool' the same
-- way). The 'Context' passed to 'buildViewerContext' is never actually
-- a real build's allocated one here: that function only ever threads
-- its @vcContext@ argument through to its result, never inspects it
-- (confirmed by reading its definition), so a context built entirely
-- from 'error' placeholders via 'envToContext' is safe -- nothing in
-- this check-only path ever forces it. (If that invariant ever
-- changes, this will fail loudly -- including in the test suite --
-- rather than silently.)
checkViewer :: forall env. [(String, SomeType)] -> EnvironmentProxy env
            -> [ToolFields] -> ViewerFields -> Either (SourceRange, String) ()
checkViewer configEnv env myTools ViewerFields{..} = do
  _ <- parseViewGeometry ViewerFields{..}
  -- (a group's table must be a `Table 2 of C` of the configuration)
  viewerGroupSource ViewerFields{..} >>= \case
    Just (TableGroup name _) -> case lookup name configEnv of
      Just (SomeType (TableType n ComplexType)) | fromSNat n == 2 -> Right ()
      Just _ -> Left (NoSourceRange, "A viewer's `group` table `" ++ name ++ "` must be a `Table 2 of C` \
                                     \(each column a side's pairing: rows a, b, c, d of s ↦ (a s + b)/(c s + d)).")
      Nothing -> Left (NoSourceRange, "A viewer's `group` is `modular`, or the name of a `Table 2 of C` \
                                      \in the configuration, not `" ++ name ++ "`.")
    _ -> Right ()
  mIterPV <- parseMaybeAttrValue vfIterLimit
  mEscPV  <- parseMaybeAttrValue vfEscape
  mVanPV  <- parseMaybeAttrValue vfVanish
  -- (`show if:` is a truth value over the configuration)
  traverse (showIfExpr vfCommon) vfShowIf >>= mapM_ (\pv ->
    withEnvFromMap (Map.fromList configEnv) $ \cenv -> withEnvironment cenv $
      case showIfValue pv cenv of
        Left err -> Left (NoSourceRange, err)
        Right _ -> Right ())

  -- Checks the main code (and, below, its tools) against the
  -- environment they actually see. Needs its own explicit
  -- type signature, polymorphic in `someEnv` separately from this
  -- function's own `env`, for the same "untouchable type variable"
  -- reason 'checkTool's caller below does: GHC can't otherwise pin
  -- down 'assertMissingViewerArgs'`s rank-n @t@ from context alone.
  let checkMainAndTools :: forall someEnv. EnvironmentProxy someEnv -> Either (SourceRange, String) ()
      checkMainAndTools someEnv =
        fromMaybe (Left (NoSourceRange, "INTERNAL ERROR: redefined internal argument")) $
          assertMissingViewerArgs someEnv $ do
            let dummyCtx :: Context DynamicValue someEnv
                dummyCtx = envToContext someEnv (\_ _ -> error "checkViewer: dummy context value forced unexpectedly")
            vc <- left (NoSourceRange,) (buildViewerContext someEnv dummyCtx vfCoord mIterPV mEscPV mVanPV)
            _  <- parseViewerScript False vfPixelVar vc vfCode
            pure ()

      viewerCheck :: Either (SourceRange, String) ()
      -- (a complex viewer's code is also given its view; see
      -- 'viewerViewEntries')
      viewEntries = viewerViewEntries vfCoord vfView (isJust vfGroup)
                    ++ [ (tiledValueName, SomeType BooleanType) | isJust vfGroup || isJust vfLattice ]
      viewerCheck
        | null viewEntries = checkMainAndTools env
        | otherwise = withEnvFromMap (Map.fromList (configEnv ++ viewEntries)) checkMainAndTools
  viewerCheck
  checkButtonConditions vfCommon configEnv myTools
  checkViewerTools configEnv myTools ViewerFields{..}

-- | What a viewer's code is given besides its configuration: its
-- window's geometry (see 'viewerGeometry'), and for a complex viewer,
-- whether it's showing the sphere, and the globe's orientation (see
-- "Actor.Viewer.Sphere"), or for a disk viewer, its view of the
-- hyperbolic plane (see "Actor.Viewer.Disk").
viewerViewEntries :: Coordinate -> ViewKind -> Bool -> [(String, SomeType)]
viewerViewEntries coord view0 grouped = viewerGeometryEntries coord ++ case coord of
  ComplexCoordinate _ | isJust (hyperbolicDisplay view0) ->
    hyperbolicViewEntries ++ (if grouped then groupEntries else [])
  ComplexCoordinate _ | view0 == SphereView -> sphereViewEntries
  ComplexCoordinate _ -> []
  RealCoordinates _ _ -> []

-- | The value a field's text (or its default) gives it: for a point of
-- the sphere, as its pair of homogeneous coordinates.
fieldValueAt :: KnownType t => Maybe FSType -> ParsedValue -> TypeProxy t -> TC (Language.Value.Value '( '[], t))
fieldValueAt mpoint e0 ty = expandStdlibCalls e0 >>= \e -> case mpoint of
  Nothing -> atType e ty
  Just pt -> lowerValueAt (strictTypeEnv mempty) pt e >>= \e' -> atType e' ty

-- | The marker saying that a field is a point of Ĉ or ℙ¹, which is in an
-- environment beside it (see 'Language.Value.Typing.surfaceTypeMarker').
pointMarker :: String -> Maybe FSType -> [(String, SomeType)]
pointMarker name mpoint = [ (surfaceTypeMarker name t, SomeType BooleanType) | Just t <- [mpoint] ]

-- | A live value of some type, for a viewer's code or its tools to read.
data LiveValue where
  LiveValue :: TypeProxy t -> Dynamic (HaskellType t) -> LiveValue

-- | A viewer's geometry, as its code and its tools can read it: the
-- size of its image in pixels (@viewer_width@, @viewer_height@), and
-- its view's center (@viewer_center@ for a complex viewer, and
-- @viewer_center_x@, @viewer_center_y@ for a real one). On the sphere,
-- the center is the globe's on the screen, 0.
viewerGeometry :: Coordinate -> Dynamic Dimensions -> Dynamic (Double, Double)
               -> [(String, LiveValue)]
viewerGeometry coord size center =
  [ ("viewer_width",  LiveValue IntegerType (fromIntegral . fst . dimToPair <$> size))
  , ("viewer_height", LiveValue IntegerType (fromIntegral . snd . dimToPair <$> size)) ]
  ++ case coord of
    ComplexCoordinate _ -> [ ("viewer_center", LiveValue ComplexType (uncurry (:+) <$> center)) ]
    RealCoordinates _ _ -> [ ("viewer_center_x", LiveValue RealType (fst <$> center))
                           , ("viewer_center_y", LiveValue RealType (snd <$> center)) ]

-- | The names and types of 'viewerGeometry'.
viewerGeometryEntries :: Coordinate -> [(String, SomeType)]
viewerGeometryEntries coord =
  [ (n, SomeType ty) | (n, LiveValue ty _) <- viewerGeometry coord (pure (Dimensions (0, 0))) (pure (0, 0)) ]

-- | How a viewer shows its points, for its tools' @pixel_size_at@ (see
-- the standard library, "Language.Stdlib"): the kind of view, the width
-- of a pixel on the screen plane, and the disk's view.
toolViewValues :: ViewKind -> Dynamic ViewKind -> Dynamic Double -> Dynamic Isometry -> [(String, LiveValue)]
toolViewValues view0 view pixelSize iso =
  (viewKindName, LiveValue IntegerType (kindCode <$> view))
  : (viewPixelSizeName, LiveValue RealType pixelSize)
  : [ (n, LiveValue RealType ((!! k) . ac <$> mobius)) | (k, n) <- zip [0 ..] viewMobiusNames ]
  -- (in the hyperbolic plane, @draw geodesic@ can be used)
  ++ [ (hyperbolicToolName, LiveValue BooleanType (pure True)) | isJust (hyperbolicDisplay view0) ]
  -- (in a sphere viewer, a tool's points are points of Ĉ)
  ++ [ (sphereViewName, LiveValue BooleanType (pure True)) | view0 == SphereView ]
  where
    kindCode = \case { PlaneView -> 0; SphereView -> 1; DiskView -> 2; HalfPlaneView -> 2 }
    mobius = viewMobius (hyperbolicModel view0) <$> (fromMaybe DiskDisplay . hyperbolicDisplay <$> view) <*> iso
    -- (a and c of the screen-to-model map)
    ac (Mobius (ar :+ ai) _ (cr :+ ci) _) = [ar, ai, cr, ci]

-- | The names and types of 'toolViewValues', for a viewer of this kind.
toolViewEntries :: ViewKind -> [(String, SomeType)]
toolViewEntries view0 =
  [ (n, SomeType ty) | (n, LiveValue ty _) <- toolViewValues view0 (pure view0) (pure 0) (pure identityIsometry) ]

-- | A viewer's geometry, and how it shows its points (see
-- 'toolViewValues'), as read-only arguments for its tools.
viewerGeometryArgs :: Coordinate -> Dynamic Dimensions -> Dynamic (Double, Double) -> [(String, LiveValue)]
                   -> Either String (SomeContext EventArgument_)
viewerGeometryArgs coord size center viewValues =
  foldM addOne (SomeContext EmptyContext) (viewerGeometry coord size center ++ viewValues)
  where
    addOne :: SomeContext EventArgument_ -> (String, LiveValue) -> Either String (SomeContext EventArgument_)
    addOne (SomeContext acc) (name, LiveValue ty v) = withKnownType ty $ case someSymbolVal name of
      SomeSymbol nameProxy ->
        case acc <#> Bind nameProxy ty (EventArgument (Just <$> getDynamic v) Nothing) EmptyContext of
          Left err -> Left err
          Right merged -> Right (withEnvironment (contextToEnv merged) (SomeContext merged))

-- | The live values of 'viewerViewEntries', from a viewer's size and
-- view.
viewerViewContext :: Coordinate -> ViewKind -> Variable Dimensions -> Variable (Double, Double)
                  -> Variable ViewKind -> Variable Globe -> Variable Isometry -> Maybe (Dynamic FoldData)
                  -> Maybe (Variable Bool)
                  -> Either String (SomeContext DynamicValue)
viewerViewContext coord view0 sizeV centerV viewV globeV isometryV mgroup mtiled = foldM addOne (SomeContext EmptyContext) entries
  where
    entries :: [(String, LiveValue)]
    entries = viewerGeometry coord (dyn sizeV) (dyn centerV)
      ++ [ (tiledValueName, LiveValue BooleanType (dyn t)) | Just t <- [mtiled] ]
      ++ case coord of
      RealCoordinates _ _ -> []
      ComplexCoordinate _ | isJust (hyperbolicDisplay view0) ->
        let display = fromMaybe DiskDisplay . hyperbolicDisplay <$> dyn viewV
            toModel = viewMobius (hyperbolicModel view0) <$> display <*> dyn isometryV
            -- (with a group, to its fold coordinates instead: see
            -- 'Actor.Viewer.Group.groupFoldCode')
            mobius = case mgroup of
              Nothing -> toModel
              Just fd -> composeMobius . fdToFold <$> fd <*> toModel
        in (hyperbolicViewName, LiveValue BooleanType (isJust . hyperbolicDisplay <$> dyn viewV))
           : (halfPlaneDisplayName, LiveValue BooleanType ((== HalfPlaneDisplay) <$> display))
           : [ (n, LiveValue RealType ((!! k) . mobiusEntries <$> mobius)) | (k, n) <- zip [0 ..] mobiusNames ]
           ++ maybe [] groupLiveValues mgroup
      -- (a viewer shows the sphere, or the plane, for good)
      ComplexCoordinate _ | view0 == SphereView ->
        (sphereViewName, LiveValue BooleanType (pure True))
        : (sphereShadingName, LiveValue RealType (dyn sphereShading))
        : [ (n, LiveValue ComplexType ((!! k) . mobiusList <$> dyn globeV)) | (k, n) <- zip [0 ..] globeMobiusNames ]
      ComplexCoordinate _ -> []
    mobiusList g = let (a, b, c, d) = globeMobius g in [a, b, c, d]
    addOne :: SomeContext DynamicValue -> (String, LiveValue) -> Either String (SomeContext DynamicValue)
    addOne (SomeContext acc) (name, LiveValue ty v) = withKnownType ty $ case someSymbolVal name of
      SomeSymbol nameProxy -> case acc <#> Bind nameProxy ty v EmptyContext of
        Left err -> Left err
        Right merged -> Right (withEnvironment (contextToEnv merged) (SomeContext merged))

-- | Type-check the tools targeting a viewer, with the coordinate and
-- limits 'buildComplexViewer' gives them.
checkViewerTools :: [(String, SomeType)] -> [ToolFields] -> ViewerFields
                 -> Either (SourceRange, String) ()
checkViewerTools configEnv myTools ViewerFields{..} = do
  mIterPV <- parseMaybeAttrValue vfIterLimit
  mEscPV  <- parseMaybeAttrValue vfEscape
  mVanPV  <- parseMaybeAttrValue vfVanish
  let toolLimits = ( fromMaybe defaultIterLimit mIterPV
                    , fromMaybe defaultMaxRadius mEscPV
                    , fromMaybe defaultMinRadius mVanPV
                    )
  forM_ myTools (checkTool (configEnv ++ viewerGeometryEntries vfCoord ++ toolViewEntries vfView) vfCoord toolLimits vfPixelVar)

-- | The pure, allocation-free check of a tool's own code, which in the
-- app is otherwise first type-checked by 'Actor.Event.buildHandlerWith'.
-- Combines the ensemble's own @\@config@ environment with this tool's
-- own declarations (mirroring 'buildToolContext's
-- 'Language.Environment.<#>'-based combining, including its rejection
-- of a name defined on both sides -- see 'checkNoDuplicateNames')
-- before type-checking its merged event-handler blocks against the
-- result, the same way 'mergeToolBlocks' feeds 'buildTool'.
checkTool :: [(String, SomeType)] -> Coordinate -> (ParsedValue, ParsedValue, ParsedValue)
          -> Maybe String -> ToolFields -> Either (SourceRange, String) ()
checkTool ensembleEnv coord limits mpixel ToolFields{..} = do
  toolEnvEntries <- checkConfigStmts tfConfig
  checkNoDuplicateNames (ensembleEnv ++ toolEnvEntries)
  withEnvFromMap (Map.fromList (ensembleEnv ++ toolEnvEntries)) $ \(env :: EnvironmentProxy env) ->
    assertMissingClickArgs env $
    assertMissingDragArgs env $
    assertMissingUnitArgs env $
    case runParsedToolScript (mergeToolBlocks tfBlocks coord limits mpixel) env of
      Left err -> Left err
      Right _  -> Right ()

buildWithValidTargets :: [(String, [ConfigStmt])]
                       -> [ViewerFields]
                       -> [ToolFields]
                       -> [String]
                       -> IO (Either (SourceRange, String) Ensemble)
buildWithValidTargets configGroups viewers tools viewerTitles = do
  eConfigConfig <- buildMaybeConfiguration (const (pure True)) AsTabs "Configuration" configGroups
  case eConfigConfig of
    Left err -> pure (Left err)
    Right configConfig -> do
      configVar <- newVariable configConfig

      let contextDyn :: Dynamic (Either String (SomeContext DynamicValue))
          contextDyn = dyn configVar >>= \case
            Nothing                -> pure (Right (SomeContext EmptyContext))
            Just Configuration{..} -> layoutContext coContents

      eViewers <- forM (zip [0 ..] viewers) $ \(n, v) -> case viewerLattice v of
        Left err -> pure (Left err)
        Right mlattice | Left err <- viewerTiled v -> pure (Left err)
                       | otherwise -> buildComplexViewer contextDyn mlattice
          [ t | t <- tools, toolTargets viewerTitles (vfTitle v) t ]
          n (withLatticeFold mlattice v)

      case sequence eViewers of
        Left err -> pure (Left err)
        Right viewerList -> do
          viewersVar      <- newVariable viewerList
          scenariosVar    <- newVariable []
          sourceScriptVar <- newVariable ""
          defaultsVar     <- newVariable Map.empty
          metadataVar     <- newVariable noMetadata
          choicesVar      <- newVariable Map.empty
          autocolorVar    <- newAutocolorState >>= newVariable
          frontendVar     <- newVariable KM.empty
          tablesVar       <- newVariable Map.empty
          encodingsVar    <- newVariable Map.empty
          pure (Right (Ensemble configVar viewersVar scenariosVar sourceScriptVar defaultsVar True
                                metadataVar choicesVar Map.empty [] autocolorVar frontendVar tablesVar encodingsVar))


------------------------------------------------------------
-- Stanza field extraction (total, so no incomplete-pattern risk)
------------------------------------------------------------

data ViewerFields = ViewerFields
  { vfTitle     :: String
  , vfCoord     :: Coordinate
  , vfCenter    :: Maybe String
  , vfPixelSize :: Maybe String
  , vfAspect    :: Maybe String
  , vfView      :: ViewKind
  , vfGroup     :: Maybe String
  , vfGroupCenter :: Maybe String
  , vfIterLimit :: Maybe String
  , vfEscape    :: Maybe String
  , vfVanish    :: Maybe String
  , vfPixelVar  :: Maybe String
  , vfShowIf    :: Maybe String
  , vfCommon    :: CommonDefs
    -- ^ The @\@common@ definitions its @show if:@ can use.
  , vfLattice   :: Maybe String
  , vfLatticeCenter :: Maybe String
  , vfTiled     :: Maybe String
  , vfCode      :: ParsedCode
  }

viewerFields :: ParsedStanza -> Maybe ViewerFields
viewerFields = \case
  ViewerStanza{..} -> Just ViewerFields
    { vfTitle = vsTitle, vfCoord = vsCoord
    , vfCenter = vsCenter, vfPixelSize = vsPixelSize, vfAspect = vsAspect, vfView = vsView
    , vfGroup = vsGroup, vfGroupCenter = vsGroupCenter
    , vfIterLimit = vsIterLimit, vfEscape = vsEscape, vfVanish = vsVanish
    , vfPixelVar = vsPixelVar
    , vfShowIf = vsShowIf, vfCommon = vsCommon
    , vfLattice = vsLattice, vfLatticeCenter = vsLatticeCenter
    , vfTiled = vsTiled
    , vfCode = vsCode
    }
  _ -> Nothing

data ToolFields = ToolFields
  { tfName     :: String
  , tfFor      :: Maybe String
  , tfShortcut :: String
  , tfIcon     :: Maybe String
  , tfDrawLayer         :: Int
  , tfRefreshOnActivate :: Bool
  , tfRefreshCanUpdate  :: Bool
  , tfOverlay  :: Bool
  , tfConfig   :: [ConfigStmt]
  , tfBlocks   :: [ParsedToolBlock]
  }

toolFields :: ParsedStanza -> Maybe ToolFields
toolFields = \case
  ToolStanza{..} -> Just ToolFields
    { tfName = tsName, tfFor = tsFor, tfShortcut = tsShortcut
    , tfIcon = tsIcon
    , tfDrawLayer = tsDrawLayer
    , tfRefreshOnActivate = tsRefreshOnActivate
    , tfRefreshCanUpdate = tsRefreshCanUpdate
    , tfOverlay = tsOverlay
    , tfConfig = tsConfig
    , tfBlocks = tsBlocks
    }
  _ -> Nothing

------------------------------------------------------------
-- Tool target resolution
------------------------------------------------------------

-- | Check up front, before doing any (more expensive) building, that
-- every @\@viewer@ title is unique and every @\@tool@'s @for@ (or its
-- absence) resolves unambiguously.
checkTitlesAndTargets :: [String] -> [ToolFields] -> Either (SourceRange, String) ()
checkTitlesAndTargets viewerTitles tools = do
  let dupes = viewerTitles \\ nub viewerTitles
  case dupes of
    (d:_) -> Left (NoSourceRange, "Two `@viewer` stanzas share the title `" ++ d ++ "`.")
    []    -> pure ()
  forM_ tools $ \ToolFields{..} -> case tfFor of
    Just title | title `notElem` viewerTitles ->
      Left (NoSourceRange, "Tool `" ++ tfName ++ "` targets an unknown viewer `" ++ title ++ "`.")
    Nothing | length viewerTitles /= 1 ->
      Left (NoSourceRange, "The tool `" ++ tfName ++ "` doesn't say which viewer it's for, and " ++
            (if null viewerTitles then "there are no viewers."
             else "there are several: say `for " ++ intercalate "` or `for " (map show viewerTitles) ++ "` in its header."))
    _ -> pure ()
  forM_ viewerTitles $ \title ->
    when (length [ () | t <- tools, tfOverlay t, toolTargets viewerTitles title t ] > 1) $
      Left (NoSourceRange, "The viewer `" ++ title ++ "` has more than one `@overlay`; " ++
                           "put everything it should show in one `on refresh:` block.")
  -- (a key does one thing in a viewer: picks a tool, or presses one of
  -- its overlay's buttons)
  forM_ viewerTitles $ \title -> do
    let mine = filter (toolTargets viewerTitles title) tools
        keys = [ (tfShortcut t, "the tool `" ++ tfName t ++ "`") | t <- mine, not (tfOverlay t) ]
            ++ [ (k, "the overlay's button \"" ++ label ++ "\"")
               | t <- mine, tfOverlay t, ConfigButton _ label k _ <- tfConfig t ]
        given = [ (map toLower k, what) | (k, what) <- keys, not (null k) ]
    forM_ given $ \(k, what) -> case k of
      [c] | c `elem` viewerKeys ->
              Left (NoSourceRange, "The shortcut " ++ k ++ " for " ++ what ++ " is taken: in a viewer, " ++
                                   [c] ++ " " ++ fromMaybe "is the viewer's own" (lookup c viewerKeyUses) ++ ".")
          | otherwise -> pure ()
      _ -> Left (NoSourceRange, "The shortcut for " ++ what ++ " should be one key, not `" ++ k ++ "`.")
    case [ (a1, a2, k) | ((k, a1) : rest) <- tails given, (k', a2) <- rest, k == k' ] of
      (a1, a2, k) : _ -> Left (NoSourceRange, "In the viewer `" ++ title ++ "`, " ++ a1 ++ " and " ++ a2 ++
                                              " both have the shortcut " ++ k ++ ".")
      [] -> pure ()
  where
    viewerKeyUses = [ ('n', "picks Navigate"), ('?', "picks Debug"), ('<', "goes back"), ('>', "goes forward")
                    , ('^', "goes to the original view"), ('@', "jumps to a view")
                    , ('=', "shows the configuration") ]
    viewerKeys = map fst viewerKeyUses

-- | Whether a tool (already validated by 'checkTitlesAndTargets') targets
-- the named viewer.
toolTargets :: [String] -> String -> ToolFields -> Bool
toolTargets viewerTitles viewerTitle ToolFields{tfFor} = case tfFor of
  Just title -> title == viewerTitle
  Nothing    -> length viewerTitles == 1

------------------------------------------------------------
-- Small construction helpers
------------------------------------------------------------

-- | Build a 'Mapped' value whose computed result is already known,
-- ignoring whatever the source variable holds. Only for fields a widget
-- never writes back to (e.g. a 'CheckBox'\/'Selection'\/'ColorPicker's own
-- variable-name label) -- anything a widget's text box can edit, like a
-- 'TextBox's 'exprValue', needs 'reactiveSomeValue' instead, or edits
-- would silently fail to take effect (see its own comment).
constMapped :: (Typeable src, Typeable a) => src -> a -> IO (Mapped src a)
constMapped srcVal result = newVariable srcVal >>= newMapped (pure (const result))

constParsed :: Typeable a => String -> Either String a -> IO (Parsed a)
constParsed = constMapped

-- | Build a genuinely reactive 'Parsed' 'SomeValue': initialized to the
-- given source text, re-parsed against the given environment every time
-- something writes new text into it. 'TextBox's 'UIVariable' is read via
-- 'layoutToArgs' (both for an ensemble's own @\@config@ panel and for a
-- tool's own config panel) through an 'EventArgument' whose getter re-reads
-- @dyn exprValue@ on every access and whose setter writes straight to
-- @source exprValue@, expecting the usual 'Mapped' re-parse-on-write
-- behavior -- unlike 'constMapped', which would silently freeze the value
-- at whatever it was built with, so an edit in the UI would appear to work
-- (the text box updates) while the value every reader sees never changes.
reactiveSomeValue :: forall env ty. (KnownEnvironment env, KnownType ty)
                   => EnvironmentProxy env -> TypeProxy ty -> String -> IO (Parsed SomeValue)
reactiveSomeValue env ty initial = do
  -- 'parseInputValue', not 'parseValue': it's what the classic codec's
  -- own 'UIVariable' text-entry field uses, and its special handling of
  -- list-typed input (wrapping bare, unbracketed text in @[...]@ before
  -- parsing) is exactly what 'toUserString's own list rendering expects
  -- on the other end -- 'toUserString' strips the brackets back off a
  -- list value for display, matching this.
  let f src = bimap (`ppFullError` src) (SomeValue env ty) (parseInputValue @env @ty src)
  newVariable initial >>= newMapped (pure f)

parseConstantE :: TypeProxy ty -> String -> Either (SourceRange, String) (HaskellType ty)
parseConstantE ty s = left (errorLocation &&& unlines . pp) (parseConstant ty s)

-- | A viewer's original view, from its @center=@, @pixel size:@, and
-- @aspect=@ attributes: its center, the width of a pixel, and the
-- height of a pixel over its width. A complex viewer's center is a
-- complex number; a real viewer's is a point @(x, y)@, or a complex
-- number @x + y i@.
parseViewGeometry :: ViewerFields -> Either (SourceRange, String) ((Double, Double), Double, Double)
parseViewGeometry ViewerFields{..} = do
  -- (a half-plane viewer's default center is i)
  let centerSrc = fromMaybe (if vfView == HalfPlaneView then "i" else "0") vfCenter
      complexCenter = (\(x :+ y) -> (x, y)) <$> parseConstantE ComplexType centerSrc
  center <- case vfCoord of
    ComplexCoordinate _ -> complexCenter
    RealCoordinates _ _ -> case parseConstant (PairType RealType RealType) centerSrc of
      Right xy -> Right xy
      Left _ -> left (\(sr, _) -> (sr, "A real viewer's `center` must be a point, like `(1, -1/2)`, \
                                       \or a complex number, not `" ++ centerSrc ++ "`."))
                     complexCenter
  -- (a hyperbolic viewer's center is the point of its model it starts
  -- showing in the middle)
  when (vfView == DiskView && not (inModel DiskModel center)) $
    Left (NoSourceRange, "A disk viewer's `center` must be a point of the disk (|center| < 1), not `"
                         ++ centerSrc ++ "`.")
  when (vfView == HalfPlaneView && not (inModel HalfPlaneModel center)) $
    Left (NoSourceRange, "A half-plane viewer's `center` must be a point of the upper half-plane \
                         \(with a positive imaginary part), not `" ++ centerSrc ++ "`.")
  pixelSize <- parseConstantE RealType (fromMaybe "1/128" vfPixelSize)
  unless (pixelSize > 0) $
    Left (NoSourceRange, "A viewer's `pixelSize` must be positive.")
  aspect <- parseConstantE RealType (fromMaybe "1" vfAspect)
  unless (aspect > 0) $
    Left (NoSourceRange, "A viewer's `aspect` must be positive.")
  pure (center, pixelSize, aspect)

parseMaybeAttrValue :: Maybe String -> Either (SourceRange, String) (Maybe ParsedValue)
parseMaybeAttrValue Nothing = Right Nothing
parseMaybeAttrValue (Just s) =
  Just <$> left (errorLocation &&& unlines . pp) (parseParsedValue s)

-- | Chain a pure validation step into an IO-returning continuation,
-- short-circuiting on 'Left'.
(>>=?) :: Either e a -> (a -> IO (Either e b)) -> IO (Either e b)
ea >>=? f = either (pure . Left) f ea
infixl 1 >>=?

------------------------------------------------------------
-- Configuration -> Layout
------------------------------------------------------------

-- | A config\/tool statement's layout. A button's @enabled if@ is
-- given its value by @enabledOf@ (see 'buttonEnabledOf').
configStmtToLayout :: (String -> Dynamic Bool) -> ConfigStmt -> IO (Either (SourceRange, String) Layout)
configStmtToLayout enabledOf = \case
  ConfigText s   -> Right . PlainText <$> newVariable s
  ConfigButton _ s _ mc -> Right . (`Button` maybe alwaysEnabled (\c -> ButtonState (enabledOf c) (Just c)) mc)
                             <$> newVariable s
  ConfigWidget w -> pure (Right (AppWidgetL w))
  ConfigDecl{..} -> buildConfigDecl cdRange cdName cdType cdPoint cdDefault cdDefaultSrc cdLabel cdChoices
  ConfigTable _ name t@(SomeType ty) -> case ty of
    TableType n _ -> Right . TableField name t <$> newVariable (emptyTable (fromIntegral (TN.fromSNat n)))
    _ -> pure (Left (NoSourceRange, "INTERNAL ERROR: `" ++ name ++ "` isn't a table"))
  ConfigRow stmts -> do
    results <- mapM (configStmtToLayout enabledOf) stmts
    case sequence results of
      Left err      -> pure (Left err)
      Right layouts -> Right . Horizontal <$> newVariable layouts
  ConfigTabs tabs -> do
    results <- forM tabs $ \(label, stmts) -> do
      pages <- sequence <$> mapM (configStmtToLayout enabledOf) stmts
      forM pages $ \layouts -> do
        tiLabel <- newVariable (Label label)
        tiBody  <- newVariable . Vertical =<< newVariable layouts
        pure TabItem{..}
    case sequence results of
      Left err    -> pure (Left err)
      Right items -> Right . Tabbed <$> newVariable items

-- | The names of every variable a config\/tool statement declares,
-- recursing into @\@row@ blocks (used for 'Actor.Tool.toolVars').
configStmtNames :: ConfigStmt -> [String]
configStmtNames = \case
  ConfigDecl{cdName} -> [cdName]
  ConfigTable _ name _ -> [name]
  ConfigRow stmts    -> concatMap configStmtNames stmts
  ConfigTabs tabs    -> concatMap (concatMap configStmtNames . snd) tabs
  ConfigText{}       -> []
  ConfigButton{}     -> []
  ConfigWidget{}     -> []

buildConfigDecl :: SourceRange -> String -> SomeType -> Maybe FSType -> ParsedValue -> String -> Maybe String -> Maybe [String]
                -> IO (Either (SourceRange, String) Layout)
buildConfigDecl sr name (SomeType (ty :: TypeProxy t)) mpoint defaultValue defaultSrc mlabel mchoices = withKnownType ty $
  let lbl = Label (fromMaybe name mlabel)

      evalDefault = case fieldValueAt mpoint defaultValue ty of
        TC (Left err) -> Left (sr, "The default value for `" ++ name ++
                                    "` doesn't match its declared type: " ++ ppError err)
        TC (Right v)  -> Right (evaluateInContext EmptyContext v)

  in case (ty, mchoices) of

    (BooleanType, _) -> evalDefault >>=? \v -> do
      labelV <- newVariable lbl
      varP   <- constParsed name (Right name)
      valueV <- newVariable v
      pure (Right (CheckBox labelV varP valueV))

    (ColorType, _) -> evalDefault >>=? \v -> do
      labelV <- newVariable lbl
      varP   <- constParsed name (Right name)
      -- Re-parsed on every write, so that the color picker (and a
      -- script or headless command setting this variable) can change it.
      valueP <- newVariable (toUserString ColorType v)
                  >>= newMapped (pure (parseConstant' ColorType))
      pure (Right (ColorPicker labelV varP valueP))

    (IntegerType, Just choices) -> evalDefault >>=? \ix ->
      if ix < 0 || ix >= fromIntegral (length choices)
      then pure (Left (sr, "The choice index " ++ show ix ++ " for `" ++ name ++
                            "` is out of range (there " ++
                            (if length choices == 1 then "is 1 choice" else
                             "are " ++ show (length choices) ++ " choices") ++ ")."))
      else do
        labelV    <- newVariable lbl
        varP      <- constParsed name (Right name)
        ixV       <- newVariable ix
        choicesV  <- newVariable choices
        pure (Right (Selection labelV varP ixV choicesV))

    (_, _) -> evalDefault >>=? \v -> do
      labelV     <- newVariable lbl
      exprNameP  <- constParsed name (Right name)
      exprTypeP  <- constParsed (ppType ty) (Right (SomeType ty))
      -- The field starts out showing the default as the script writes it
      -- (`1/2`, not `0.50000000000000`), except where a field's text is
      -- written differently from a script's: text (no quotes) and lists
      -- (no brackets). Or if the script's text is spread over several
      -- lines, or somehow doesn't read back in the field.
      let rendered = showFieldValue mpoint ty v
          asWritten = case ty of
            TextType -> False
            ListType _ -> False
            _ -> not (null defaultSrc) && '\n' `notElem` defaultSrc
      exprValueP <- case mpoint of
        Nothing -> reactiveSomeValue EmptyEnvProxy ty (if asWritten then defaultSrc else rendered)
        Just _ -> do
          -- (a list's text is written without its brackets)
          let bracketed src = case mpoint of
                Just (ListT _) -> "[" ++ src ++ "]"
                _ -> src
              f src = bimap (`ppFullError` src) (SomeValue EmptyEnvProxy ty)
                        (first Left (parseParsedValue (bracketed src)) >>= \e ->
                           first Right (case fieldValueAt mpoint e ty of TC r -> r))
          newVariable (if asWritten then defaultSrc else rendered) >>= newMapped (pure f)
      getDynamic (dyn exprValueP) >>= \case
        Right _ -> pure ()
        Left _ -> setValue' (source exprValueP) rendered
      pure (Right (TextBox labelV (UIVariable exprNameP exprTypeP exprValueP mpoint)))


-- | One @\@config@ stanza's statements, stacked vertically.
buildStanzaBody :: (String -> Dynamic Bool) -> [ConfigStmt] -> IO (Either (SourceRange, String) Layout)
buildStanzaBody enabledOf stmts = do
  results <- mapM (configStmtToLayout enabledOf) stmts
  case sequence results of
    Left err      -> pure (Left err)
    Right layouts -> Right . Vertical <$> newVariable layouts

-- | How a configuration window arranges its titled groups: the
-- project's own window shows one tab per @\@config@ title, while a
-- tool's panel shows its one group in a titled box.
data ConfigArrangement = AsTabs | AsPanels

-- | Titled groups of config statements, combined into one
-- 'Configuration'. 'Nothing' when there are no groups at all (so the
-- ensemble ends up with no configuration panel). Groups sharing a title
-- are merged, in order, into the first one's place.
buildMaybeConfiguration :: (String -> Dynamic Bool) -> ConfigArrangement -> String -> [(String, [ConfigStmt])]
                         -> IO (Either (SourceRange, String) (Maybe Configuration))
buildMaybeConfiguration _ _ _ [] = pure (Right Nothing)
buildMaybeConfiguration enabledOf arrangement overallTitle stanzaGroups = do
  let titles = nub (map fst stanzaGroups)
      merged = [ (t, concat [ b | (t', b) <- stanzaGroups, t' == t ]) | t <- titles ]
  bodyResults <- mapM (buildStanzaBody enabledOf . snd) merged
  case sequence bodyResults of
    Left err -> pure (Left err)
    Right bodies -> do
      titleP   <- constParsed overallTitle (Right overallTitle)
      sizeV    <- newVariable (Dimensions (400, 400))
      groups   <- forM (zip titles bodies) $ \(t, body) ->
                    (,) <$> newVariable (Label t) <*> newVariable body
      contents <- case arrangement of
        AsTabs   -> Tabbed <$> newVariable [ TabItem l b | (l, b) <- groups ]
        AsPanels -> Vertical <$> newVariable [ Panel l b | (l, b) <- groups ]
      pure (Right (Just (Configuration titleP sizeV contents)))

------------------------------------------------------------
-- Viewer -> ComplexViewer
------------------------------------------------------------

-- | A type-appropriate placeholder value, used only to seed a context
-- entry that a correct script will always overwrite before ever
-- reading it (see 'hoistedOutputCtx' in 'buildComplexViewer').
zeroHaskellValue :: TypeProxy t -> HaskellType t
zeroHaskellValue = \case
  BooleanType    -> False
  IntegerType    -> 0
  RealType       -> 0
  ComplexType    -> 0
  RationalType   -> (0, 0)
  ColorType      -> black
  VoidType       -> ()
  ImageType      -> 0
  ListType _     -> []
  TextType       -> ""
  PairType x y   -> (zeroHaskellValue x, zeroHaskellValue y)
  TableType n _  -> emptyTable (fromIntegral (TN.fromSNat n))

-- | Declare one more name in an environment, for use in a 'Kleisli'
-- chain (@declareE p1 t1 \<=\< declareE p2 t2 \<=\< ...@) building up a
-- bookkeeping-extended environment one name at a time.
declareE :: forall n t e. KnownSymbol n
         => Proxy n -> TypeProxy t -> EnvironmentProxy e
         -> Either (SourceRange, String) (EnvironmentProxy ('(n, t) ': e))
declareE _ t e = case lookupEnv' (Proxy @n) e of
  Found' _ _ -> Left (NoSourceRange, "Internal error: duplicate `" ++ symbolVal (Proxy @n) ++ "`.")
  Absent' pf -> Right (recallIsAbsent pf $ declare t e)

-- | The bookkeeping names the part of a viewer's code that's run once per
-- render (see 'hoistViewerCode') is checked with, on top of its
-- configuration: the stopping-condition state its loops need, and the
-- pixel's position and step and the output color (which it doesn't use,
-- but the viewer's code is written to see). The order matters: it's
-- exactly the order 'buildComplexViewer's @letInEnv@ chain discharges
-- them in.
type HoistedBookkeeping e =
  '(InternalIterations, 'IntegerT) ': '(InternalStuck, 'BooleanT) ':
  '(InternalIterationLimit, 'IntegerT) ': '(InternalEscapeRadius, 'RealT) ':
  '(InternalVanishingRadius, 'RealT) ': '(InternalX, 'RealT) ':
  '(InternalY, 'RealT) ': '(InternalDX, 'RealT) ': '(InternalDY, 'RealT) ':
  '("color", 'ColorT) ': e

-- | Declares the 'HoistedBookkeeping' names.
declareBookkeeping :: forall e. EnvironmentProxy e
                   -> Either (SourceRange, String) (EnvironmentProxy (HoistedBookkeeping e))
declareBookkeeping e0 =
      declareE (Proxy @InternalIterations)      IntegerType
  <=< declareE (Proxy @InternalStuck)           BooleanType
  <=< declareE (Proxy @InternalIterationLimit)  IntegerType
  <=< declareE (Proxy @InternalEscapeRadius)    RealType
  <=< declareE (Proxy @InternalVanishingRadius) RealType
  <=< declareE (Proxy @InternalX)               RealType
  <=< declareE (Proxy @InternalY)               RealType
  <=< declareE (Proxy @InternalDX)              RealType
  <=< declareE (Proxy @InternalDY)              RealType
  <=< declareE (Proxy @"color")                 ColorType
  $ e0

-- | Type-check the part of a viewer's code that's run once per render,
-- with the 'HoistedBookkeeping' names.
checkHoistedCode :: forall someEnv. EnvironmentProxy someEnv -> Set String -> ParsedCode
                 -> Either (SourceRange, String)
                      (EnvironmentProxy (HoistedBookkeeping someEnv), Code (HoistedBookkeeping someEnv))
checkHoistedCode env results parsedCode = do
  env' <- declareBookkeeping env
  -- (all it has to do is work out its results, which the rest of the
  -- viewer's code reads: see "Language.Code.DeadCode")
  code <- left (errorLocation &&& unlines . pp) (runExpandedCodeFor results env' parsedCode)
  pure (env', code)

-- | Build the @n@th (counting from 0) @\@viewer@ of a script. Its
-- window's size, position, and resizability start from fixed defaults
-- here; a frontend that remembers them (the wx UI, via
-- @wx-properties:@) replaces them before showing the viewer. The
-- default positions are staggered by @n@ -- the first viewer opens at
-- @100x100@, the next at @130x130@, and so on -- so that several
-- viewers don't all open stacked exactly on top of one another.
buildComplexViewer :: Dynamic (Either String (SomeContext DynamicValue))
                    -> Maybe LatticeSpec
                    -> [ToolFields]
                    -> Int
                    -> ViewerFields
                    -> IO (Either (SourceRange, String) ComplexViewer)
buildComplexViewer contextDyn mlattice myTools n ViewerFields{..} =
  parseViewGeometry ViewerFields{..} >>=? \(centerVal, pixelVal, aspectVal) ->
  viewerGroupSource ViewerFields{..} >>=? \groupSource ->
  parseMaybeAttrValue vfIterLimit >>=? \mIterPV ->
  parseMaybeAttrValue vfEscape >>=? \mEscPV ->
  parseMaybeAttrValue vfVanish >>=? \mVanPV ->
  traverse (showIfExpr vfCommon) vfShowIf >>=? \mShowIfPV ->
  -- (`show if:` must be a truth value over the configuration, as
  -- 'checkViewer' checks too)
  showIfProblem contextDyn mShowIfPV >>= \problem -> (\k -> maybe k (pure . Left . (NoSourceRange,)) problem) $
  -- (and a lattice's periods are the configuration's values)
  latticeProblem contextDyn mlattice >>= \lproblem -> (\k -> maybe k (pure . Left . (NoSourceRange,)) lproblem) $ do

    cvTitleP     <- constParsed vfTitle (Right vfTitle)
    -- The view: a complex viewer can show the plane or the sphere, each
    -- starting from the script's `center=` (and its `pixel size:`, for
    -- the one `view=` picks).
    -- A viewer of the hyperbolic plane starts with its view showing the
    -- script's `center=` (a point of its model, the disk or the half-plane)
    -- at its display's middle (the disk's center, in the middle of the
    -- window; or i, 1/pixelSize pixels above the real axis, which is
    -- along the window's bottom edge: see 'displayScreen').
    -- On the sphere, the globe fills the window, and the script's
    -- `pixel size:` is the size on the sphere of a pixel in the middle,
    -- which the zoom sets (a pixel there is the zoom times the screen's).
    let globePixel = globeScreenPixelSize (600, 600)
        originalGlobe = globeFacingRolled centerVal 0
          (maybe 1 (const (clampGlobeZoom (pixelVal / globePixel))) vfPixelSize)
        originalIsometry = isometryFacing (modelToDisk (hyperbolicModel vfView) centerVal)
        planePixel = case vfView of
          PlaneView -> pixelVal
          _ -> 1 / 128
        -- (the script's `pixel size:` is for the display its `view=` names)
        hyperbolicPixels =
          ( if vfView == DiskView then maybe defaultDiskPixelSize (const pixelVal) vfPixelSize else defaultDiskPixelSize
          , if vfView == HalfPlaneView then maybe defaultHalfPlanePixelSize (const pixelVal) vfPixelSize else defaultHalfPlanePixelSize )
    cvViewV      <- newVariable vfView
    -- (with a lattice or a group, whether it shows all of its tiles)
    cvTiledV     <- traverse newVariable (either (const Nothing) id (viewerTiled ViewerFields{..}))
    cvGlobeV     <- newVariable originalGlobe
    cvIsometryV  <- newVariable originalIsometry
    -- (on the sphere, the globe is centered on the screen; so is the disk;
    -- the half-plane's real axis is along the window's bottom edge)
    cvCenterV    <- newVariable (case hyperbolicDisplay vfView of
                                   Just display -> fst (displayScreen display 600 (snd hyperbolicPixels))
                                   Nothing | vfView == SphereView -> (0, 0)
                                           | otherwise -> centerVal)
    cvSizeV      <- newVariable (Dimensions (600, 600))  -- (see cvCenterV)
    -- (its group, if it has one, ready to fold with)
    groupCache   <- newIORef Nothing
    let groupStatus = (\src -> groupFoldDyn (hyperbolicModel vfView) groupCache src contextDyn) <$> groupSource
        groupDyn = fmap (either (const noFolding) id) <$> groupStatus
        groupProblem = maybe (pure Nothing) (fmap (either Just (const Nothing))) groupStatus
    cvPositionV  <- newVariable (Dimensions (100 + 30 * n, 100 + 30 * n))
    cvCanResizeV <- newVariable True

    cvPixelM     <- constMapped vfPixelVar (Right vfPixelVar)
    cvEscapeP    <- constParsed (fromMaybe "" vfEscape) (Right mEscPV)
    cvVanishP    <- constParsed (fromMaybe "" vfVanish) (Right mVanPV)
    cvIterLimP   <- constParsed (fromMaybe "" vfIterLimit) (Right mIterPV)

    let -- A viewer built as it's written, all of its code run for each pixel.
        plainBuild :: forall someEnv. KnownEnvironment someEnv
                   => Context DynamicValue someEnv
                   -> Either (SourceRange, String) SomeViewerWithContext
        plainBuild ctx =
          let env = contextToEnv ctx
          in fromMaybe (Left (NoSourceRange, "INTERNAL ERROR: redefined internal argument")) $
             assertMissingViewerArgs env $ do
               vc <- left (NoSourceRange,) (buildViewerContext env ctx vfCoord mIterPV mEscPV mVanPV)
               code <- parseViewerScript False vfPixelVar vc vfCode
               pure (SomeViewerWithContext ctx code Nothing)

        -- A viewer whose code has a part that's the same for every pixel
        -- (see 'hoistViewerCode'): that part's results are added to its
        -- context, as variables (starting out with placeholder values,
        -- until it runs), and the rest of its code reads them. That part
        -- is checked with the bookkeeping variables a loop needs, though
        -- it can't use the pixel's.
        hoistedBuild :: forall cEnv. KnownEnvironment cEnv
                     => Split -> Context DynamicValue cEnv
                     -> Either (SourceRange, String) SomeViewerWithContext
        hoistedBuild Split{..} configCtx =
          case hoistedOutputCtx [ (name, withType ty SomeType) | (name, ty) <- splitOutputs ] of
            Left err -> Left (NoSourceRange, err)
            Right (SomeContext outputCtx) -> case configCtx <#> outputCtx of
              Left err -> Left (NoSourceRange, err)
              Right ctx -> withEnvironment (contextToEnv ctx) $
                let env = contextToEnv ctx
                in fromMaybe (Left (NoSourceRange, "INTERNAL ERROR: redefined internal argument")) $
                   assertMissingViewerArgs env $ do
                     vc <- left (NoSourceRange,) (buildViewerContext env ctx vfCoord mIterPV mEscPV mVanPV)
                     -- (both parts have been expanded already: see
                     -- 'hoistViewerCode')
                     code <- parseViewerScript True vfPixelVar vc splitRest
                     (env', prefix0) <- checkHoistedCode env (Set.fromList (map fst splitOutputs)) splitPrefix
                     let (_, prefix) = (env', prefix0)
                           & letInEnv (Const (Scalar typeProxy 0))
                           & letInEnv (Const (Scalar typeProxy False))
                           & letInEnv (fromMaybe (Const (Scalar typeProxy 100)) (vcIterLimit vc))
                           & letInEnv (fromMaybe (Const (Scalar typeProxy 10.0)) (vcEscapes vc))
                           & letInEnv (fromMaybe (Const (Scalar typeProxy 0.0001)) (vcVanishes vc))
                           -- (the pixel's variables, which it doesn't use)
                           & letInEnv (Const (Scalar RealType 0))
                           & letInEnv (Const (Scalar RealType 0))
                           & letInEnv (Const (Scalar RealType 0))
                           & letInEnv (Const (Scalar RealType 0))
                           & letInEnv (Const (Scalar ColorType grey))
                     pure (SomeViewerWithContext ctx code (Just prefix))

        -- A context entry for each result of the part of the code that's
        -- run once per render, holding a placeholder value of its type
        -- until that part runs.
        hoistedOutputCtx :: [(String, SomeType)] -> Either String (SomeContext DynamicValue)
        hoistedOutputCtx = foldM addOne (SomeContext EmptyContext)
          where
            addOne :: SomeContext DynamicValue -> (String, SomeType) -> Either String (SomeContext DynamicValue)
            addOne (SomeContext acc) (name, SomeType ty) = withKnownType ty $
              case someSymbolVal name of
                SomeSymbol nameProxy ->
                  case acc <#> Bind nameProxy ty (pure (zeroHaskellValue ty)) EmptyContext of
                    Left err -> Left err
                    Right merged -> Right (withEnvironment (contextToEnv merged) (SomeContext merged))

        runBuild :: Either String (SomeContext DynamicValue)
                 -> Either (SourceRange, String) SomeViewerWithContext
        runBuild = \case
          Left err -> Left (NoSourceRange, err)
          Right (SomeContext (configOnly :: Context DynamicValue cEnv0)) ->
            -- (with the viewer's view, for a complex viewer)
            case viewerViewContext vfCoord vfView cvSizeV cvCenterV cvViewV cvGlobeV cvIsometryV groupDyn cvTiledV of
              Left err -> Left (NoSourceRange, err)
              Right (SomeContext viewCtx) -> case configOnly <#> viewCtx of
                Left err -> Left (NoSourceRange, err)
                Right withView -> withEnvironment (contextToEnv withView) (buildIn withView)

        buildIn :: forall cEnv. KnownEnvironment cEnv
                => Context DynamicValue cEnv -> Either (SourceRange, String) SomeViewerWithContext
        buildIn configCtx =
          -- (the part of the code that's the same for every pixel runs
          -- once per render, if there is one, and building the viewer
          -- that way works; otherwise, it's built as it is)
          case hoistViewerCode vfPixelVar vfCoord (contextToEnv configCtx) vfCode of
            Just split | Right v <- hoistedBuild split configCtx -> Right v
            _ -> plainBuild configCtx

        codeMapper :: Dynamic (CodeString -> Either (SourceRange, String) SomeViewerWithContext)
        codeMapper = const . runBuild <$> contextDyn

    cvCodeSourceV <- newVariable (CodeString "")
    cvCodeM       <- newMapped codeMapper cvCodeSourceV

    let toolLimits :: (ParsedValue, ParsedValue, ParsedValue)
        toolLimits = ( fromMaybe defaultIterLimit mIterPV
                     , fromMaybe defaultMaxRadius mEscPV
                     , fromMaybe defaultMinRadius mVanPV
                     )

    -- Force the viewer's code now, rather than leaving it to whatever
    -- later consumer happens to be the first to read 'cvCode' (typically
    -- the UI, when the project is opened). A deep typecheck error inside
    -- a lazily-deferred 'Mapped' value that nothing has forced yet would
    -- otherwise surface as a silently-empty/broken viewer rather than a
    -- build error here -- a failure mode this project has been bitten by
    -- before, when opening a migrated example silently did nothing.
    codeResult <- getDynamic cvCodeM
    case codeResult of
      Left err -> pure (Left err)
      Right _ -> do
        eTools <- mapM (buildTool vfCommon contextDyn vfCoord toolLimits vfPixelVar) (filter (not . tfOverlay) myTools)
        eOverlay <- mapM (buildTool vfCommon contextDyn vfCoord toolLimits vfPixelVar) (filter tfOverlay myTools)
        case (,) <$> sequence eTools <*> sequence eOverlay of
          Left err -> pure (Left err)
          Right (toolList, overlays) -> do
            cvToolsV <- newVariable toolList
            pure $ Right ComplexViewer
              { cvTitle = cvTitleP
              , cvSize = cvSizeV
              , cvPosition = cvPositionV
              , cvCanResize = cvCanResizeV
              , cvCenter = centerVal
              , cvPixelSize = planePixel
              , cvAspect = aspectVal
              , cvCoord = vfCoord
              , cvView = vfView
              , cvViewV = cvViewV
              , cvTiledV = cvTiledV
              , cvOriginalTiled = either (const Nothing) id (viewerTiled ViewerFields{..})
              , cvGlobeV = cvGlobeV
              , cvIsometryV = cvIsometryV
              , cvCenterV = cvCenterV
              , cvOriginalGlobe = originalGlobe
              , cvOriginalIsometry = originalIsometry
              , cvHyperbolicPixelSizes = hyperbolicPixels
              , cvPixel = cvPixelM
              , cvEscapeRadius = cvEscapeP
              , cvVanishRadius = cvVanishP
              , cvIterationLimit = cvIterLimP
              , cvCode = cvCodeM
              , cvTools = cvToolsV
              , cvOverlay = listToMaybe overlays
              , cvOverlayTimers = [ timer | t <- myTools, tfOverlay t, timer <- toolBlockTimers (tfBlocks t) ]
              , cvOverlayButtons = [ OverlayButton label shortcut
                                       (maybe alwaysEnabled (\c -> ButtonState (buttonEnabledOf vfCommon contextDyn c) (Just c)) mc)
                                   | t <- myTools, tfOverlay t
                                   , ConfigButton _ label shortcut mc <- tfConfig t ]
              , cvGroup = groupDyn
              , cvGroupProblem = groupProblem
              , cvVisible = maybe (pure True) (`showIfDynamic` contextDyn) mShowIfPV
              , cvLattice = (`latticeDynamic` contextDyn) <$> mlattice
              }

------------------------------------------------------------
-- Tool -> Tool
------------------------------------------------------------

-- | Build a 'Tool' from its parsed fields. A tool stanza's own leading
-- declarations (if any) become its own configuration panel -- built here
-- by reusing 'buildMaybeConfiguration' exactly as a @\@config@ stanza
-- group would be, and set as the tool's 'toolConfig'. From there, wiring
-- those variables into the tool's own event handlers at runtime is
-- entirely existing, unmodified machinery: 'buildToolContext' (called by
-- the UI when a tool is activated) already combines a non-'Nothing'
-- 'toolConfig' with the ensemble context before running the tool's
-- script, for a classic YAML tool's @configuration:@ key exactly the
-- same way.
--
-- Its buttons' @enabled if@ conditions read the configuration's values
-- (@contextDyn@) and the tool's own (which only exist once its panel is
-- built, hence the 'fixIO': nothing reads a condition's value before
-- then).
buildTool :: CommonDefs -> Dynamic (Either String (SomeContext DynamicValue))
          -> Coordinate -> (ParsedValue, ParsedValue, ParsedValue) -> Maybe String -> ToolFields
          -> IO (Either (SourceRange, String) Tool)
buildTool defs contextDyn coord limits mpixel ToolFields{..} = do
  (eToolConfig, _) <- fixIO $ \ ~(_, toolContext) -> do
    e <- if null tfConfig
         then pure (Right Nothing)
         else buildMaybeConfiguration (buttonEnabledOf defs toolContext) AsPanels tfName [(tfName, tfConfig)]
    let ownContext = case e of
          Right (Just cfg) -> layoutContext (coContents cfg)
          _ -> pure (Right (SomeContext EmptyContext))
        both a b = case SomeContext' a <> SomeContext' b of SomeContext' c -> c
    pure (e, both <$> ownContext <*> contextDyn)
  case eToolConfig of
    Left err -> pure (Left err)
    Right toolConfigValue -> do
      nameP      <- constParsed tfName (Right tfName)
      shortcutV  <- newVariable tfShortcut
      shortHelpV <- newVariable ""
      helpV      <- newVariable ""
      iconV      <- newVariable tfIcon
      let ti = ToolInfo { tiName = nameP, tiShortcut = shortcutV, tiShortHelp = shortHelpV
                         , tiHelp = helpV, tiIcon = iconV }

      layerV             <- newVariable tfDrawLayer
      refreshOnActivateV <- newVariable tfRefreshOnActivate
      refreshCanUpdateV  <- newVariable tfRefreshCanUpdate
      configV            <- newVariable toolConfigValue
      showConfigV        <- newVariable (const (pure ()))
      scriptM            <- constMapped (CodeString "") (mergeToolBlocks tfBlocks coord limits mpixel)
      handlerV           <- newVariable (\_ _ -> Nothing)
      timersV            <- newVariable (toolBlockTimers tfBlocks)

      let toolVarNames = Set.fromList (concatMap configStmtNames tfConfig)

      pure $ Right Tool
        { toolInfo = ti
        , toolDrawLayer = layerV
        , toolRefreshOnActivate = refreshOnActivateV
        , toolRefreshCanUpdate = refreshCanUpdateV
        , toolConfig = configV
        , toolShowConfig = showConfigV
        , toolScript = scriptM
        , toolEventHandler = handlerV
        , toolVars = pure toolVarNames
        , toolTimers = timersV
        }

data HaskellValueOrError :: Symbol -> FSType -> Exp Type
type instance Eval (HaskellValueOrError name t) = Either String (HaskellType t)

-- | Run an ensemble: make its configuration panel and its viewers, with
-- their code compiled. ('prepareEnsemble' and 'showEnsemble', one after
-- the other.)
runEnsemble :: Backend -> UI -> Ensemble -> IO ()
runEnsemble backend ui ens = prepareEnsemble backend ens >>= showEnsemble ui

-- | An ensemble whose viewers' code is compiled, ready to be shown.
data PreparedEnsemble = PreparedEnsemble
  { peConfiguration :: Maybe (String, Layout)
    -- ^ the configuration panel's title and layout, if it has one
  , peEnvironment :: Dynamic (Either String SomeEnvironment)
  , peViewers :: [ShowViewer]
  }

-- | How to show a prepared viewer, given the UI's handle for its
-- ensemble, how the UI makes a viewer, and the action that shows the
-- configuration panel.
newtype ShowViewer = ShowViewer
  (forall h. h -> MakeViewer h -> IO () -> IO ())

type MakeViewer h = h -> IO () -> SomeContext EventArgument_ -> IO () -> Viewer -> IO (IO ())

-- | The part of running an ensemble that doesn't involve the UI: working
-- out its configuration's values and compiling its viewers' code, which
-- can take a while. It can be done on any thread (it doesn't change any
-- value something might be watching), and stopped (by an asynchronous
-- exception) at any point, with nothing to undo. Fails (with
-- 'BadEnsemble') if the configuration doesn't make sense.
prepareEnsemble :: Backend -> Ensemble -> IO PreparedEnsemble
prepareEnsemble backend Ensemble{..} = do
  (someContext, configArgs, peConfiguration) <- getDynamic ensembleConfiguration >>= \case
    Nothing -> pure (SomeContext EmptyContext, SomeContext EmptyContext, Nothing)
    Just Configuration{..} -> do
      title <- fromRight "???" <$> getDynamic coTitle
      layoutContext' coContents >>= \case
        Left err -> throwIO (BadEnsemble err)
        Right c  -> layoutToArgs coContents >>= \case
          SomeContext' (Left err)   -> throwIO (BadEnsemble err)
          SomeContext' (Right args) -> pure (c, args, Just (title, coContents))

  let peEnvironment = maybe (pure $ Right $ SomeEnvironment EmptyEnvProxy) (layoutEnv . coContents) =<< dyn ensembleConfiguration

  viewers <- getDynamic ensembleViewers
  autocolorState <- getDynamic ensembleAutocolor
  peViewers <- forM viewers (prepareComplexViewer backend autocolorState someContext configArgs)
  pure PreparedEnsemble{..}

-- | Show a prepared ensemble: its configuration panel, then its viewers.
-- On the UI's thread.
showEnsemble :: UI -> PreparedEnsemble -> IO ()
showEnsemble UI{..} PreparedEnsemble{..} = do
  project <- newEnsemble
  showConfig <- maybe (pure (pure ())) (uncurry (makeLayout project)) peConfiguration
  watchDynamic peEnvironment $ \env' -> putStrLn ("ENV: " ++ show env')
  let mkViewer' x1 x2 = makeViewer x1 x2 peEnvironment
  forM_ peViewers $ \(ShowViewer showIt) -> showIt project mkViewer' showConfig

-- | Prepare a viewer: compile its code (see 'prepareEnsemble'), giving
-- the way to show it. A shown viewer can be rebuilt (prepared and shown
-- again, at once).
prepareComplexViewer :: Backend
                     -> AutocolorState
                     -> SomeContext DynamicValue'
                     -> SomeContext EventArgument_
                     -> ComplexViewer
                     -> IO ShowViewer
prepareComplexViewer backend autocolorState someContext configArgs ComplexViewer{..} =
   prepare
  where
   rebuild :: forall h. h -> MakeViewer h -> IO () -> IO ()
   rebuild project mkViewer showConfig = prepare >>= \(ShowViewer showIt) -> showIt project mkViewer showConfig

   -- (shown: made with the UI, starting over from the original view)
   shown :: Viewer -> ShowViewer
   shown v = ShowViewer $ \project mkViewer showConfig -> do
     setValue' (vCenter v) (vOriginalCenter v)
     -- FIXME, we should grab the "close this window" action and do something with it
     void $ mkViewer project showConfig configArgs (rebuild project mkViewer showConfig) v

   prepare = do

    let coordNames = coordinateNames cvCoord
    let vTitle    = source cvTitle
        vSize     = cvSize
        vPosition = cvPosition

    vCanResize <- getDynamic cvCanResize
    Dimensions (_, height0) <- getDynamic cvSize
    Dimensions (width0, _) <- getDynamic cvSize
    let vOriginalView = cvView
        vOriginalGlobe = cvOriginalGlobe
        vOriginalPlaneView = (cvCenter, cvPixelSize)
        -- (on the sphere, the globe is centered on the screen, and fills it)
        (vOriginalCenter, vOriginalPixelSize) = case cvView of
          PlaneView -> vOriginalPlaneView
          SphereView -> ((0, 0), globeScreenPixelSize (width0, height0))
          DiskView -> ((0, 0), fst cvHyperbolicPixelSizes)
          HalfPlaneView -> displayScreen HalfPlaneDisplay height0 (snd cvHyperbolicPixelSizes)
        vOriginalAspect = cvAspect
        vCoordinate = cvCoord
        vView = cvViewV
        vGlobe = cvGlobeV
        vIsometry = cvIsometryV
        vOriginalIsometry = cvOriginalIsometry
        vOriginalHyperbolicPixelSizes = cvHyperbolicPixelSizes
        vGroup = cvGroup
        vLattice = cvLattice
        vTiled = cvTiledV
        vOriginalTiled = cvOriginalTiled
    -- (the same variable the viewer's code and tools read the
    -- center from, starting over from the original view when it's
    -- shown: see 'shown')
    let vCenter = cvCenterV
    vPixelSize <- newVariable vOriginalPixelSize
    -- (the globe fills the window, whatever its size)
    when (cvView == SphereView) $ void $ watchDynamic cvSize $ \(Dimensions wh) ->
      setValue' vPixelSize (globeScreenPixelSize wh)
    vAspect <- newVariable vOriginalAspect
    vBackendOverride <- newVariable Nothing

    let vSaveView = pure ()

    (vDrawCmds, vDrawCmdsChanged, vDrawSink) <- makeToolRunnerForLayer (bToolRunnerFactory backend)

    let lookupAutocolor = autocolorLookup autocolorState
        -- (a tool is also given its viewer's geometry)
        vBuildToolHandler layer args script =
          case viewerGeometryArgs cvCoord (dyn vSize) (dyn vCenter)
                                  (toolViewValues vOriginalView (dyn vView) (dyn vPixelSize) (dyn vIsometry)) of
            Left err -> pure (Left err)
            Right geometry -> case SomeContext' (Right args) <> SomeContext' (Right geometry) of
              SomeContext' (Left err) -> pure (Left err)
              SomeContext' (Right args') ->
                -- (a grouped viewer's tools get points folded into the
                -- group's polygon, as its code does)
                fmap (maybe id foldingDispatcher vGroup . maybe id latticeFoldingDispatcher vLattice)
                  <$> runTool (bToolRunner backend) lookupAutocolor vDrawSink layer args' script

    -- The overlay's dispatcher is built the first time it's needed (and
    -- kept, as a tool's is once it's selected); the lock also keeps two
    -- refreshes (say, the window's and a movie frame's) from interleaving
    -- their drawings.
    overlayDispatcher <- newMVar Nothing
    overlayStopped <- newIORef False
    let overlayHandler overlay = \case
          Just d -> pure d
          Nothing -> do
            script <- getDynamic (dyn (toolScript overlay))
            d <- either (Left . displayException) id
                   <$> tryNonAsync (vBuildToolHandler overlayDrawLayer configArgs script)
            either (\err -> hPutStrLn stderr ("The overlay couldn't be built: " ++ err)) (const (pure ())) d
            pure d
        vRefreshOverlay flag pxDims = forM_ cvOverlay $ \overlay ->
          modifyMVar_ overlayDispatcher $ \cached -> readIORef overlayStopped >>= \case
           True -> pure cached
           False -> do
            dispatcher <- overlayHandler overlay cached
            forM_ dispatcher $ \dispatch -> forM_ (dispatch pxDims Refresh) $ \refresh ->
              tryNonAsync (startHandlerRun refresh flag >>= \apply ->
                             -- (stopped meanwhile: no effect)
                             readIORef overlayStopped >>= \stopped -> unless stopped apply) >>= \case
                Left err
                  | Just HandlerCancelled <- fromException err -> pure ()
                  | otherwise -> hPutStrLn stderr ("The overlay's `on refresh:` block failed: " ++ displayException err)
                Right () -> pure ()
            pure (Just dispatcher)

        -- (built as a refresh would build it, but run by whoever asked,
        -- outside the lock: a long button shouldn't hold up refreshes)
        vOverlayHandler pxDims event = case cvOverlay of
          Nothing -> pure Nothing
          Just overlay -> modifyMVar overlayDispatcher $ \cached -> do
            dispatcher <- overlayHandler overlay cached
            pure (Just dispatcher, either (const Nothing) (\dispatch -> dispatch pxDims event) dispatcher)
        vOverlayButtons = cvOverlayButtons
        vOverlayTimers = cvOverlayTimers

        vStopOverlay = forM_ cvOverlay $ \_ -> do
          writeIORef overlayStopped True
          dsClear (vDrawSink overlayDrawLayer)

        -- (any configuration value, not only the ones the overlay reads:
        -- refreshing it is cheap next to re-rendering the viewer)
        vListenOverlay action = case (cvOverlay, someContext) of
          (Nothing, _) -> pure (pure ())
          -- (not while the viewer's hidden by its `show if:`; and once
          -- more when it's shown again)
          (Just _, SomeContext ctx) -> do
            let whenShown = getDynamic cvVisible >>= \shown' -> when shown' action
            stopValues <- watchDynamic (anyChanged ctx) (\_ -> whenShown)
            stopVisible <- watchDynamic cvVisible (\shown' -> when shown' action)
            pure (stopValues >> stopVisible)
          where
            anyChanged :: forall env. Context DynamicValue' env -> Dynamic ()
            anyChanged = \case
              Bind _ _ v ctx' -> (<>) <$> (const () <$> v) <*> anyChanged ctx'
              EmptyContext -> pure ()

    getDynamic cvCode >>= \case

      Left (_, err) -> do
        drawsGrey <- laterHere (pure (Right (cpuViewer allGrey)))
        let vTools = dyn cvTools
            vSelectTool = Nothing
            vCodeWithArgs = CodeWithArgs (pure $ Right EmptyContext) Nothing
                              (ViewerChain [(Cpu, drawsGrey)])
            vListen = const (pure $ pure ())
            vVisible = cvVisible

        putStrLn ("Can't build viewer: " ++ err)
        pure (shown Viewer{..})

      Right (SomeViewerWithContext context code mprefix) -> do

        let env = contextToEnv context
            -- (a value only the part run once per render reads counts too)
            prefixUsedVars = maybe Set.empty (\p -> execState (usedVarsInCode p) Set.empty) mprefix
            usedVars = (`Set.difference` Set.fromList coordNames) (execState (usedVarsInCode code) Set.empty `Set.union` prefixUsedVars)

            vListen :: IO () -> IO (IO ())
            vListen = \action -> do
              let changed :: forall env. Context DynamicValue' env -> Dynamic ()
                  changed = \case
                    Bind n _t v ctx'
                      | symbolVal n `Set.member` usedVars
                        -> ((<>) <$> (const () <$> v) <*> changed ctx')
                      | otherwise -> changed ctx'
                    EmptyContext  -> pure ()
              let cc = (\(SomeContext c) -> changed c) someContext
              -- (and redraw when colors already given out by autocolor
              -- tables change; but a hidden viewer isn't drawn, until
              -- it's shown again: see 'vVisible')
                  whenShown = getDynamic cvVisible >>= \shown' -> when shown' action
              stopValues <- watchDynamic cc (\_ -> whenShown)
              stopAutocolor <- watchDynamic (autocolorEdits autocolorState) (\_ -> whenShown)
              stopVisible <- watchDynamic cvVisible (\shown' -> when shown' action)
              -- (and when it switches between all of its tiles and only
              -- its fundamental domain)
              stopTiled <- maybe (pure (pure ())) (\t -> watchDynamic (dyn t) (\_ -> whenShown)) cvTiledV
              pure (stopValues >> stopAutocolor >> stopVisible >> stopTiled)
            vVisible = cvVisible

        withEnvironment env $ do

          -- (with a group whose table can't be used, the viewer is
          -- paused, saying why)
          let vGetArgs = getDynamic cvGroupProblem >>= \case
                Just problem -> pure (Left problem)
                Nothing -> vGetArgsFromConfig
              vGetArgsFromConfig = case someContext of
                SomeContext context' -> case sameEnvironment (contextToEnv context) (contextToEnv context') of
                  Just Refl -> do
                    rawResult <- mapContextM @DynamicValue' @HaskellValueOrError (\_ _ -> getDynamic) context'
                    case mapContextM (\_ _ -> id) rawResult of
                      Left err -> pure $
                        Left ("Viewer paused until this issue with the configuration is addressed:\n" ++
                              err)
                      r -> pure r
                  Nothing ->
                    -- The context has the results of the part of the code
                    -- run once per render too: configuration values are
                    -- read live from someContext, and those results,
                    -- which it doesn't have, from their placeholders
                    -- (that part sets them before any pixel is drawn).
                    let liveEnv = contextToEnv context'
                    in do
                      result <- mapContextM @DynamicValue @HaskellValueOrError
                        (\name ty val ->
                          case lookupEnv name ty liveEnv of
                            Found pf -> withKnownType ty $ getDynamic (getBinding context' pf)
                            _        -> Right <$> getDynamic val)
                        context
                      pure (mapContextM (\_ _ -> id) result)

          vSelectTool <- if all (`Map.member` envToMap env) coordNames
                           then Just <$> makeSelectTool cvCoord else pure Nothing
          let vTools = maybe id (:) vSelectTool <$> dyn cvTools

          -- Each of the platform's backends compiles the viewer when it's
          -- first needed, once; the first in the app's order that accepts
          -- it does so now, while the project's loading (or, if that takes
          -- a while, in the background: see 'meanwhileRenderer').
          chain <- forM (bViewerCompilers backend) $ \(b, compiler) -> fmap (b,) $
            (if compilesBehind b then laterBehind else laterHere) $
            compileViewer compiler lookupAutocolor code >>= traverse (\fun0 -> case mprefix of
              Nothing -> pure fun0
              Just prefix -> hoistedViewerFunction (bRunOnce backend lookupAutocolor) env prefix fun0)
          order <- normalizeOrder <$> getDynamic backendPreference
          let compileFirst = \case
                [] -> pure ()
                b : bs -> case lookup b chain of
                  Nothing -> compileFirst bs
                  Just compiled -> awaitUntil preparingTime compiled >>= \case
                    Just (Left _) -> compileFirst bs
                    _ -> pure ()
          compileFirst order
          let vCodeWithArgs = CodeWithArgs vGetArgs (Just code) (ViewerChain chain)
          pure (shown Viewer{..})

layoutToArgs :: Layout -> IO (SomeContext' EventArgument_)
layoutToArgs = \case
  Vertical   xs -> getDynamic xs >>= mapM layoutToArgs <&> mconcat
  Horizontal xs -> getDynamic xs >>= mapM layoutToArgs <&> mconcat
  Panel _ lo    -> getDynamic lo >>= layoutToArgs
  Tabbed ts     -> getDynamic ts >>= mapM (getDynamic . dyn . tiBody >=> layoutToArgs) <&> mconcat
  PlainText _   -> pure mempty
  TableField name0 (SomeType ty) v -> pure $ case (ty, someSymbolVal name0) of
    -- (a table a tool hands back is frozen: viewers may now read it)
    (TableType{}, SomeSymbol name) -> withKnownType ty $
      let arg = EventArgument (Just <$> getDynamic (dyn v))
                              (Just (\_ t -> freezeTable t >> setValue' v t))
      in SomeContext' $ Right $ SomeContext $ Bind name ty arg EmptyContext
    _ -> SomeContext' (Left "expected a table type")
  Button{}     -> pure mempty
  AppWidgetL{} -> pure mempty
  Selection _ n x _ -> getDynamic (dyn n) <&> \case
    Left err -> SomeContext' (Left err)
    Right name0 -> case someSymbolVal name0 of
      SomeSymbol name ->
        SomeContext' $ Right $ SomeContext $ Bind name IntegerType (mutableVar x) EmptyContext
  CheckBox _ n b -> getDynamic (dyn n) <&> \case
    Left err -> SomeContext' (Left err)
    Right name0 -> case someSymbolVal name0 of
      SomeSymbol name ->
        SomeContext' $ Right $ SomeContext $ Bind name BooleanType (mutableVar b) EmptyContext
  ColorPicker _ n c -> getDynamic (dyn n) <&> \case
    Left err -> SomeContext' (Left err)
    Right name0 -> case someSymbolVal name0 of
      SomeSymbol name ->
        SomeContext' $ Right $ SomeContext $ Bind name ColorType (mutableArg c) EmptyContext
  TextBox _ UIVariable{..} -> getDynamic (dyn exprName) >>= \case
    Left err -> pure $ SomeContext' (Left err)
    Right name0 -> case someSymbolVal name0 of
      SomeSymbol name -> getDynamic (dyn exprValue) <&> \case
        Left err -> SomeContext' (Left err)
        Right (SomeValue env (ty :: TypeProxy ty) _) -> case env of
          BindingProxy{} -> SomeContext' (Left "Tool configuration variables must have empty environments")
          EmptyEnvProxy  -> withKnownType ty $
            let arg :: EventArgument ty
                arg = EventArgument getter setter
                getter = getDynamic (dyn exprValue) <&> \case
                  Left _ -> Nothing
                  Right (SomeValue env' ty' v') -> case env' of
                    BindingProxy{} -> Nothing
                    EmptyEnvProxy -> case sameHaskellType ty ty' of
                      Nothing -> Nothing
                      Just Refl -> Just (evaluate v' EmptyContext)
                -- (a point of the sphere is written as one: ∞, say)
                setter = Just (\t v -> setValue' (source exprValue) (showFieldValue exprPoint t v))
                marker :: String -> SomeContext' EventArgument_
                marker m = case someSymbolVal m of
                  SomeSymbol mp ->
                    let true :: EventArgument 'BooleanT
                        true = EventArgument (pure (Just True)) Nothing
                    in SomeContext' (Right $ SomeContext $ Bind mp BooleanType true EmptyContext)
            in SomeContext' (Right $ SomeContext $ Bind name ty arg EmptyContext)
               <> mconcat [ marker m | (m, _) <- pointMarker name0 exprPoint ]



  -- | A standard tool for selecting the clicked point
makeSelectTool :: Coordinate -> IO Tool
makeSelectTool coord = do
  let dep1 = pure (Right noCommonDefs)
      dep2 = pure (Right coord)
      dep3 = pure (Right (defaultIterLimit, defaultMaxRadius, defaultMinRadius))
      dep4 = pure (Right Nothing)
  tool <- deserializeWith (dep1, dep2, dep3, dep4) (selectToolJson (showCoordinate coord))
  either (error . ("Internal error: " ++)) pure tool

-- (it sets the viewer's variable, a configuration value, to the point
-- clicked, or where the pointer is during a drag)
selectToolJson :: String -> ByteString
selectToolJson n = "{ \"name\": \"Select " <> UTF8.fromString n <> "\", \"shortcut\": \"S\", \"script\": \"on click:\\n  "
                   <> UTF8.fromString n <> " <- click\\n\" }"

-- | Run an action, catching any exception it throws except an
-- asynchronous one (a cancellation, say), which is rethrown.
tryNonAsync :: IO a -> IO (Either SomeException a)
tryNonAsync action = try action >>= \case
  Left err | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
  r -> pure r

------------------------------------------------------------
-- Groups (see "Actor.Viewer.Group")
------------------------------------------------------------

-- | Where a viewer's group (@modulo the group@) comes from: built in, or a table of
-- the configuration (with the polygon's center).
data GroupSource = BuiltinGroup Group | TableGroup String (Double, Double)

viewerGroupSource :: ViewerFields -> Either (SourceRange, String) (Maybe GroupSource)
viewerGroupSource ViewerFields{..} = case vfGroup of
  Nothing -> Right Nothing
  Just g -> do
    let model = hyperbolicModel vfView
    center <- case vfGroupCenter of
      Nothing -> Right Nothing
      Just src -> do
        c <- (\(x :+ y) -> (x, y)) <$> parseConstantE ComplexType src
        unless (inModel model c) $
          Left (NoSourceRange, "A group's `centered at` must be a point of the hyperbolic plane, not `" ++ src ++ "`.")
        pure (Just c)
    pure $ Just $ case g of
      "modular" -> BuiltinGroup (let gr = modularGroup model in maybe gr (\c -> gr { groupCenter = c }) center)
      name -> TableGroup name (fromMaybe (if model == DiskModel then (0, 0) else (0, 1)) center)

-- | A viewer's group, ready to fold with, as its configuration changes;
-- or what's wrong with its table. A table with nothing in it yet (one a
-- tool or overlay fills in, say) folds nothing, without complaint.
-- Getting a table's group ready is done once for each version of the
-- table.
groupFoldDyn :: HyperbolicModel -> IORef (Maybe ((ForeignPtr Word8, [Int], Int), Either String FoldData))
             -> GroupSource -> Dynamic (Either String (SomeContext DynamicValue)) -> Dynamic (Either String FoldData)
groupFoldDyn model cache src contextDyn = case src of
  BuiltinGroup g -> pure (prepareGroup model g)
  TableGroup name c -> contextDyn >>= \case
    -- (a problem with the configuration is reported as such)
    Left _ -> pure (Right noFolding)
    Right sctx -> case lookupSomeContextByName name sctx of
      Just (FoundBinding (TableType _ ComplexType) v) -> cachedFold name c <$> v
      _ -> pure (Right noFolding)
  where
    cachedFold name c t = unsafePerformIO $ do
      let version = (tableBuffer t, tableDims t, tableVersion t)
      readIORef cache >>= \case
        Just (k, fd) | k == version -> pure fd
        _ -> do
          let fd | product (tableDims t) == 0 = Right noFolding
                 | otherwise = either (\err -> Left ("The group's table, `" ++ name ++ "`, can't be used: " ++ err)) Right
                                      (groupFromTable c t >>= prepareGroup model)
          writeIORef cache (Just (version, fd))
          pure fd

-- | A viewer's @show if:@, typed as a truth value in the configuration's
-- environment (with the standard library's functions expanded).
-- | A viewer's @show if:@, as an expression: what it uses of the
-- project's @\@common@ (values, and one-line functions) put in place.
showIfExpr :: CommonDefs -> String -> Either (SourceRange, String) ParsedValue
showIfExpr = conditionExpr "a viewer's `show if:`"

-- | A condition worked out apart from any code (@what@, in messages): a
-- viewer's @show if:@, or a button's @enabled if@. It can use @common's
-- values and one-line functions, and compares numbers up to the
-- configuration's @vanishing_radius@, as code does.
conditionExpr :: String -> CommonDefs -> String -> Either (SourceRange, String) ParsedValue
conditionExpr what defs src = do
  e <- left (errorLocation &&& unlines . pp)
            (parse (valueGrammarWithFunctions (funNames defs) Set.empty) (tokenize src))
  let shown = "[internal] shown"
      stmts = case withUsedCommon defs (Stmt NoSourceRange (SDecl shown Nothing e)) of
        Stmt _ (SBlock ss) -> ss
        s -> [s]
      -- (the values, as local bindings around it, and the functions)
      bindAll funs = \case
        [] -> Right (funs, e)
        Stmt _ (SDecl n _ v) : _ | n == shown -> Right (funs, v)
        Stmt sr (SDecl n mty v) : rest ->
          fmap (\b -> Syn sr (ELet n (maybe v (Syn sr . ECast v) mty) b)) <$> bindAll funs rest
        Stmt _ (SFun f ps body) : rest ->
          let funs' = Map.insert f (FunDef ps body funs') funs in bindAll funs' rest
        Stmt _ (SFunction f _ _) : _ -> notOneLine f
        Stmt _ (SProc f _ _) : _ -> notOneLine f
        _ : rest -> bindAll funs rest
      notOneLine f = Left ("`" ++ f ++ "` has a body, and " ++ what ++ " is worked out apart from any \
                           \code, so it can only use @common's values and one-line functions.")
  (funs, e') <- left (NoSourceRange,) (bindAll Map.empty stmts)
  case expandCalls funs e' of
    TC (Left err) -> Left (NoSourceRange, capitalized what ++ " can't be worked out: " ++ ppError err)
    TC (Right x) -> Right (Syn NoSourceRange (ELet internalVanishingRadius (Syn NoSourceRange (EVar "vanishing_radius")) x))
  where
    capitalized = \case { c : cs -> toUpper c : cs; "" -> "" }

showIfValue :: forall env. KnownEnvironment env => ParsedValue -> EnvironmentProxy env
            -> Either String (Language.Value.Value '(env, 'BooleanT))
showIfValue = truthValue "A viewer's `show if:` says whether it's shown, from the configuration's \
                         \values, so it must be a truth value that only uses them: "

-- | A truth value, as a value over @env@; or why it isn't one (after
-- @why@).
truthValue :: forall env. KnownEnvironment env => String -> ParsedValue -> EnvironmentProxy env
           -> Either String (Language.Value.Value '(env, 'BooleanT))
truthValue why pv _ = case expandStdlibCalls pv >>= \e -> atType e BooleanType of
  TC (Left err) -> Left (why ++ ppError err)
  TC (Right v) -> Right v

-- | Whether a button with this @enabled if@ can be pressed, as the values
-- it reads change (see 'showIfDynamic'). A condition that doesn't make
-- sense leaves it enabled ('checkButtonConditions' reports it).
buttonEnabledOf :: CommonDefs -> Dynamic (Either String (SomeContext DynamicValue)) -> String -> Dynamic Bool
buttonEnabledOf defs contextDyn src = case conditionExpr "a button's `enabled if`" defs src of
  Left _ -> pure True
  Right pv -> showIfDynamic pv contextDyn

-- | A viewer's tools' and overlay's buttons' @enabled if@ conditions are
-- truth values, over the configuration's values (and a tool's own).
checkButtonConditions :: CommonDefs -> [(String, SomeType)] -> [ToolFields] -> Either (SourceRange, String) ()
checkButtonConditions defs configEnv myTools = forM_ myTools $ \t -> do
  own <- if tfOverlay t then pure [] else checkConfigStmts (tfConfig t)
  let buttons = concatMap buttonsIn (tfConfig t)
      buttonsIn = \case
        ConfigButton sr label _ (Just c) -> [(sr, label, c)]
        ConfigRow xs -> concatMap buttonsIn xs
        ConfigTabs ts -> concatMap (concatMap buttonsIn . snd) ts
        _ -> []
      reads' = if tfOverlay t then "the configuration's values" else "the configuration's values and its tool's"
  forM_ buttons $ \(sr, label, c) -> do
    pv <- left (\(_, err) -> (sr, err)) (conditionExpr "a button's `enabled if`" defs c)
    withEnvFromMap (Map.fromList (configEnv ++ own)) $ \cenv -> withEnvironment cenv $
      case truthValue ("The button \"" ++ label ++ "\"'s `enabled if` says when it can be pressed, from " ++
                       reads' ++ ", so it must be a truth value that only uses them: ") pv cenv of
        Left err -> Left (sr, err)
        Right _ -> Right ()

-- | A viewer's lattice (`modulo the lattice`, and @centered at@), if it has one;
-- only a viewer of the plane can.
viewerLattice :: ViewerFields -> Either (SourceRange, String) (Maybe LatticeSpec)
viewerLattice ViewerFields{..} = case vfLattice of
  Nothing
    | isJust vfLatticeCenter -> Left (NoSourceRange, "`centered at` is the center of the lattice's \
                                                     \parallelogram, so it needs a `modulo the lattice` too.")
    | otherwise -> Right Nothing
  Just src
    | vfView /= PlaneView -> Left (NoSourceRange, "`modulo the lattice` folds the plane, so only a viewer \
                                                  \of the plane can have one (not one `on the " ++ viewName ++ "`).")
    | otherwise -> do
        mpv <- parseMaybeAttrValue (Just src)
        mcenter <- parseMaybeAttrValue vfLatticeCenter
        case mpv of
          Nothing -> Right Nothing
          Just pv -> left (NoSourceRange,) (Just <$> latticeSpec vfCoord pv mcenter)
  where viewName = case vfView of
          SphereView -> "sphere"
          DiskView -> "disk"
          HalfPlaneView -> "half-plane"
          PlaneView -> "plane"

-- | A viewer, with its lattice's fold (if it has one) before its code
-- (see 'Actor.Viewer.Lattice.latticeFoldCode').
--
-- And, for a viewer with a lattice or a group, the statement after its
-- code (and its colorizer) that greys out pixels outside the fundamental
-- domain, while it shows only that domain (see 'viewerTiled').
withLatticeFold :: Maybe LatticeSpec -> ViewerFields -> ViewerFields
withLatticeFold mspec vf
  | isNothing mspec && isNothing (vfGroup vf) = vf
  | otherwise = vf { vfCode = case vfCode vf of
      Stmt sr (SBlock ss) -> Stmt sr (SBlock (fold ++ ss ++ shade))
      c@(Stmt sr _) -> Stmt sr (SBlock (fold ++ [c] ++ shade)) }
  where
    fold = maybe [] (latticeFoldCode (vfCoord vf)) mspec
    shade = [fundamentalDomainShade (if isJust mspec then latticeMoved else groupMoved)]

-- | Whether a viewer starts out showing all of its tiles (@tiled:@, true
-- by default), if it has a lattice or a group; only those can have one.
viewerTiled :: ViewerFields -> Either (SourceRange, String) (Maybe Bool)
viewerTiled ViewerFields{..}
  | isNothing vfLattice && isNothing vfGroup = case vfTiled of
      Nothing -> Right Nothing
      Just _ -> Left (NoSourceRange, "A viewer's `tiled:` setting says whether it shows all of its tiles or only its \
                                     \fundamental domain, so it needs a `modulo the lattice` or a `modulo the group` too.")
  | otherwise = case vfTiled of
      Nothing -> Right (Just True)
      Just "true" -> Right (Just True)
      Just "false" -> Right (Just False)
      Just other -> Left (NoSourceRange, "A viewer's `tiled:` is `true` or `false`, not `" ++ other ++ "`.")

-- | What's wrong with a lattice's periods and center, as values of the
-- configuration (in its environment), if anything.
latticeProblems :: forall env. KnownEnvironment env => LatticeSpec -> EnvironmentProxy env -> [String]
latticeProblems LatticeSpec{..} env = [ err | pv <- [lsA, lsB, lsCenter], Left err <- [check pv] ]
  where
    check pv = case lsType of
      ComplexT -> () <$ latticeValue pv ComplexType env
      _ -> () <$ latticeValue pv (PairType RealType RealType) env

-- | A lattice's period (or center), typed as a value of the configuration.
latticeValue :: forall env t. KnownEnvironment env => ParsedValue -> TypeProxy t -> EnvironmentProxy env
             -> Either String (Language.Value.Value '(env, t))
latticeValue pv ty _ = withKnownType ty $ case expandStdlibCalls pv >>= \e -> atType e ty of
  TC (Left err) -> Left ("A viewer's `modulo the lattice` (and its `centered at`) are worked out from the configuration's \
                         \values, each " ++ (case ty of { ComplexType -> "a complex number"; _ -> "a pair of real numbers" })
                         ++ ": " ++ ppError err)
  TC (Right v) -> Right v

-- | What's wrong with a viewer's lattice, as the configuration is now.
latticeProblem :: Dynamic (Either String (SomeContext DynamicValue)) -> Maybe LatticeSpec -> IO (Maybe String)
latticeProblem contextDyn = \case
  Nothing -> pure Nothing
  Just spec -> getDynamic contextDyn <&> \case
    Right (SomeContext ctx) -> let env = contextToEnv ctx in
      withEnvironment env (listToMaybe (latticeProblems spec env))
    Left _ -> Nothing

-- | A viewer's lattice, as the configuration's values change (nothing,
-- while they can't be worked out).
latticeDynamic :: LatticeSpec -> Dynamic (Either String (SomeContext DynamicValue)) -> Dynamic (Maybe Lattice)
latticeDynamic LatticeSpec{..} contextDyn = contextDyn >>= \case
  Left _ -> pure Nothing
  Right (SomeContext ctx) -> let env = contextToEnv ctx in withEnvironment env $
    let point pv = case lsType of
          ComplexT -> evaluate <$> latticeValue pv ComplexType env
          _ -> (\v c -> let (x, y) = evaluate v c in x :+ y) <$> latticeValue pv (PairType RealType RealType) env
    in case (,,) <$> point lsA <*> point lsB <*> point lsCenter of
         Left _ -> pure Nothing
         Right (fa, fb, fc) -> (\c -> Just (Lattice (fa c) (fb c) (fc c)))
                                 <$> mapContextM @DynamicValue @HaskellValue (\_ _ x -> x) ctx

-- | A tool's dispatcher, its events' points folded into a lattice's
-- parallelogram (by the lattice's value when the event's handler runs).
latticeFoldingDispatcher :: Dynamic (Maybe Lattice) -> ToolDispatcher -> ToolDispatcher
latticeFoldingDispatcher latD dispatch dims event = folded <$ dispatch dims event
  where
    folded = HandlerRun $ \flag -> do
      mlat <- getDynamic latD
      let f p = maybe p (\lat -> planePoint (foldLatticePoint lat (homPlane p))) mlat
          event' = case event of
            Click p -> Click (f p)
            DoubleClick p -> DoubleClick (f p)
            Drag p q -> Drag (f p) (f q)
            DragDone p q -> DragDone (f p) (f q)
            other -> other
      case dispatch dims event' of
        Just r -> startHandlerRun r flag
        Nothing -> pure (pure ())

-- | What's wrong with a viewer's @show if:@, as the configuration is now,
-- if anything (see 'showIfValue').
showIfProblem :: Dynamic (Either String (SomeContext DynamicValue)) -> Maybe ParsedValue -> IO (Maybe String)
showIfProblem contextDyn = \case
  Nothing -> pure Nothing
  Just pv -> getDynamic contextDyn <&> \case
    Right (SomeContext ctx) -> let env = contextToEnv ctx in
      withEnvironment env (either Just (const Nothing) (showIfValue pv env))
    Left _ -> Nothing

-- | Whether a viewer with this @show if:@ is shown, as the configuration's
-- values change. (A problem with the configuration, reported as such,
-- leaves it shown.)
showIfDynamic :: ParsedValue -> Dynamic (Either String (SomeContext DynamicValue)) -> Dynamic Bool
showIfDynamic pv contextDyn = contextDyn >>= \case
  Left _ -> pure True
  Right (SomeContext ctx) -> let env = contextToEnv ctx in withEnvironment env $
    case showIfValue pv env of
      Left _ -> pure True
      Right v -> evaluate v <$> mapContextM @DynamicValue @HaskellValue (\_ _ x -> x) ctx

-- | A group's values, for a grouped viewer's code (see
-- 'Actor.Viewer.Group.groupValueNames').
groupLiveValues :: Dynamic FoldData -> [(String, LiveValue)]
groupLiveValues fd = zip (map snd groupValueNames)
  [ LiveValue (ListType RealType) (map fst . fdWedges <$> fd)
  , LiveValue (ListType IntegerType) (map (fromIntegral . snd) . fdWedges <$> fd)
  , LiveValue (ListType ComplexType) (map sideNormal . fdSides <$> fd)
  , LiveValue (ListType RealType) (map sideReach . fdSides <$> fd)
  , LiveValue (ListType ComplexType) (map ((\(Mobius a _ _ _) -> a) . sideMap) . fdSides <$> fd)
  , LiveValue (ListType ComplexType) (map ((\(Mobius _ b _ _) -> b) . sideMap) . fdSides <$> fd)
  , LiveValue (ListType ComplexType) (map ((\(Mobius _ _ c _) -> c) . sideMap) . fdSides <$> fd)
  , LiveValue (ListType ComplexType) (map ((\(Mobius _ _ _ d) -> d) . sideMap) . fdSides <$> fd)
  , LiveValue (ListType ComplexType) (map sideCircle . fdSides <$> fd)
  , LiveValue (ListType RealType) (map sideRadius . fdSides <$> fd)
  , LiveValue (ListType ComplexType) ((\(Mobius a b c d) -> [a, b, c, d]) . fdFromFold <$> fd) ]

-- | A tool's dispatcher, its events' points folded into a group's polygon
-- (by the group's value when the event's handler runs).
foldingDispatcher :: Dynamic FoldData -> ToolDispatcher -> ToolDispatcher
foldingDispatcher fdD dispatch dims event = folded <$ dispatch dims event
  where
    folded = HandlerRun $ \flag -> do
      fd <- getDynamic fdD
      -- (a hyperbolic viewer's points are points of its plane: [z : 1])
      let f = planePoint . foldModelPoint fd . homPlane
          event' = case event of
            Click p -> Click (f p)
            DoubleClick p -> DoubleClick (f p)
            Drag p q -> Drag (f p) (f q)
            DragDone p q -> DragDone (f p) (f q)
            other -> other
      case dispatch dims event' of
        Just r -> startHandlerRun r flag
        Nothing -> pure (pure ())
