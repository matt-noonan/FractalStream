{-# language OverloadedStrings #-}

-- | What a project's tables held when it was saved (the tables that
-- weren't empty), which a project file keeps in a @.fsz@ archive (see
-- PROJECT_FILES.md). A table on disk is two files: its elements, packed
-- ('Language.Table.packTable'), and a description of them, beside it:
--
-- > # tables/crits.yaml
-- > type: Table 3 of (ℂ × ℤ)
-- > size: [120, 120, 2]
-- > origin: [-2.0, 1.5]
-- > step: [0.025, 0.025]
-- > encoding: raw
-- > file: crits.bin
-- > sha256: 3f2a...
--
-- (@file:@ is beside the description), and the project's @manifest:@
-- says where each table's description is, by name:
--
-- > manifest:
-- >   tables:
-- >     crits: tables/crits.yaml
--
-- The same two files, in a zip of their own, are a table exported from
-- a project (and imported into one).
--
-- Like @values:@ ("Actor.SavedValues"), these are where a project was
-- left, not part of what it is, so the apps restore them and fsrun
-- ignores them (unless asked); and saving them is up to the user, since
-- they can be big.
module Actor.SavedTables
  ( SavedTable(..)
  , SavedTables
  , EncodedTable(..)
  , EncodedTables
  , encodedTables
  , readSavedTables
  , writeSavedTables
  , tableFiles
  , readTableAt
  , loadSavedTable
  , saveTable
  , captureTables
  , applySavedTables
  , TableSummary(..)
  , summarizeTables
  ) where

import FractalStream.Prelude

import Data.DynamicValue
import Language.Type
import Language.Table

import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson
import Data.Aeson.Types (parseEither)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Map as Map
import Data.IORef (newIORef, modifyIORef', readIORef)
import Control.Exception (SomeException, try)
import Numeric (showHex)
import Data.Char (isAlphaNum)
import qualified Data.Yaml as YAML
import Codec.Picture
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign.ForeignPtr (castForeignPtr)

-- | One saved table.
data SavedTable = SavedTable
  { stType   :: String
  , stSize   :: [Int]
  , stOrigin :: (Double, Double)
  , stStep   :: (Double, Double)
  , stData   :: BL.ByteString
    -- ^ the packed elements (read from the archive as they're needed)
  , stSha256 :: Maybe String
    -- ^ what their SHA-256 should be, as the manifest says (in hex)
  , stEncoded :: Maybe EncodedTable
    -- ^ the files it was read from, if they're in an encoding that's only
    --   for reading
  }

-- | A table's files, as they were, in an encoding that's only for reading
-- (a picture, or fixed point): they're written back as they are, as long
-- as the table holds what's in them ('writeSavedTables').
data EncodedTable = EncodedTable
  { enDescription :: BL.ByteString
  , enFile        :: FilePath
    -- ^ its elements' file's name, as the description has it
  , enBytes       :: BL.ByteString
  , enType        :: String
  , enSize        :: [Int]
  , enOrigin      :: (Double, Double)
  , enStep        :: (Double, Double)
  , enSha256      :: String
    -- ^ of its packed elements (not the file's bytes)
  }

type EncodedTables = Map String EncodedTable

-- | The tables' files that are in encodings only for reading.
encodedTables :: SavedTables -> EncodedTables
encodedTables = Map.mapMaybe stEncoded

type SavedTables = Map String SavedTable

data TableEncoding = RawTable | PngTable | JpegTable | FixedTable

instance FromJSON TableEncoding where
  parseJSON = withText "encoding" $ \case
    "raw"    -> pure RawTable
    "png"    -> pure PngTable
    "jpeg"   -> pure JpegTable
    "fixed"  -> pure FixedTable
    encoding -> fail ("its encoding is " ++ show encoding ++ ", which this version of " ++
                      "FractalStream can't read")

-- | How a @fixed@ table's numbers are stored (see 'decodeFixed').
data FixedSpec = FixedSpec
  { fxBits :: Int
  , fxComponents :: Int
  , fxRanges :: [(Double, Double)]
  }

-- | A table's description: what's in its file, and where that is
-- (beside the description).
data TableInfo = TableInfo
  { tiFile :: FilePath
  , tiEncoding :: TableEncoding
  , tiType :: String
  , tiSize :: [Int]
  , tiOrigin :: (Double, Double), tiStep :: (Double, Double), tiSha256 :: Maybe String
  , tiFixed :: Maybe FixedSpec }

instance FromJSON TableInfo where
  parseJSON = withObject "table" $ \o -> do
    enc <- o .:? "encoding" .!= RawTable
    fixed <- case enc of
      FixedTable -> Just <$> (FixedSpec <$> o .: "bits" <*> o .: "components" <*> o .: "ranges")
      _ -> pure Nothing
    TableInfo <$> o .: "file" <*> pure enc <*> o .: "type"
              <*> o .: "size" <*> o .: "origin"
              <*> o .: "step" <*> o .:? "sha256" <*> pure fixed

-- | The tables a project's @manifest:@ says it has (each by its
-- description's path), from its archive's files (by path); and a warning
-- for each one that can't be had.
readSavedTables :: KM.KeyMap Value -> Map FilePath BL.ByteString -> (SavedTables, [String])
readSavedTables manifest files = case KM.lookup "tables" manifest of
  Nothing -> (Map.empty, [])
  Just v -> case parseEither parseJSON v of
    Left err -> (Map.empty, ["ignoring the manifest's tables, which can't be read: " ++ err])
    Right (entries :: Map String FilePath) ->
      let one (name, path) = either (\why -> Left ("ignoring the saved table `" ++ name ++ "`: " ++ why))
                                    (\st -> Right (name, st))
                                    (readTableAt files path)
          results = map one (Map.toList entries)
      in (Map.fromList (rights results), lefts results)

-- | The table whose description is at this path among these files (its
-- elements' file beside it), or why it can't be had.
readTableAt :: Map FilePath BL.ByteString -> FilePath -> Either String SavedTable
readTableAt files path = do
  described <- maybe (Left ("its description " ++ show path ++ " isn't there")) Right (Map.lookup path files)
  TableInfo{..} <- either (\e -> Left ("its description can't be read: " ++ show e)) Right
                     (YAML.decodeEither' (BL.toStrict described))
  let file = folderOf path ++ tiFile
  bytes0 <- maybe (Left ("its file " ++ show file ++ " isn't there")) Right (Map.lookup file files)
  bytes <- case (tiEncoding, tiFixed) of
    (FixedTable, Just spec) -> decodeFixed spec tiSize bytes0
    _ -> convertBytes tiEncoding bytes0
  let encoded = EncodedTable { enDescription = described, enFile = tiFile, enBytes = bytes0
                             , enType = tiType, enSize = tiSize, enOrigin = tiOrigin, enStep = tiStep
                             , enSha256 = hex (SHA256.hashlazy bytes) }
  pure SavedTable
    { stType = tiType, stSize = tiSize, stOrigin = tiOrigin, stStep = tiStep
    , stData = bytes, stSha256 = tiSha256
    , stEncoded = case tiEncoding of { RawTable -> Nothing; _ -> Just encoded } }
  where
    -- (archive paths: always with /, whatever the platform)
    folderOf p = reverse (dropWhile (/= '/') (reverse p))

convertBytes :: TableEncoding -> BL.ByteString -> Either String BL.ByteString
convertBytes enc bs = case enc of
    RawTable  -> pure bs
    FixedTable -> Left "a fixed-point table needs its bits, components and ranges"
    PngTable  -> imgToBytes <$> decodePng (BL.toStrict bs)
    JpegTable -> imgToBytes <$> decodeJpeg (BL.toStrict bs)
  where
    imgToBytes img =
      let (fptr, offset, len) = VS.unsafeToForeignPtr (imageData $ convertRGB8 img)
      in BL.fromStrict $ BSI.fromForeignPtr (castForeignPtr fptr) offset len

-- | A table of real or complex numbers (or tuples of them) stored in
-- fixed point, a load-only format, lossy as JPEG is (made by
-- dev-tools/tables/fixed_encode.py): each of a cell's @components@ reals
-- is an integer of @bits@ bits, scaled to the range given for it in its
-- layer (a layer is a value of the table's last index; a 1-dimensional
-- table is one layer), as @lo + q (hi - lo) / (2^bits - 1)@. @ranges@
-- lists the ranges layer by layer, component by component. In the file,
-- each layer's values of each component, in the table's order, are stored
-- as differences from the one before (modulo 2^(8 bytes)), in as many
-- little-endian bytes as the bits need; and then the whole file is
-- byte-shuffled: every value's first byte, then every value's second
-- byte, and so on. (Smooth data compresses far better so.) The result is
-- the table's packed elements, eight-byte reals, as a raw table's are.
decodeFixed :: FixedSpec -> [Int] -> BL.ByteString -> Either String BL.ByteString
decodeFixed FixedSpec{..} dims bs0 = do
  let bs = BL.toStrict bs0
      width = (fxBits + 7) `div` 8
      cells = product dims
      layers = if length dims >= 2 then last dims else 1
      perLayer = cells `div` max 1 layers
      count = cells * fxComponents
      top = 2 ^ fxBits - 1 :: Double
      modulus = 2 ^ (8 * width) :: Integer
  when (fxBits < 1 || fxBits > 32) $ Left ("its bits, " ++ show fxBits ++ ", should be from 1 to 32")
  when (fxComponents < 1) $ Left "its components should be at least 1"
  when (length fxRanges /= layers * fxComponents) $
    Left ("it has " ++ show (length fxRanges) ++ " ranges, but needs " ++ show (layers * fxComponents)
          ++ " (one for each of its " ++ show fxComponents ++ " components in each of its "
          ++ show layers ++ " layers)")
  when (BS.length bs /= count * width) $
    Left ("its file has " ++ show (BS.length bs) ++ " bytes, but should have " ++ show (count * width))
  let rangeArr = VS.fromList (concat [ [lo, hi] | (lo, hi) <- fxRanges ])
      byteAt i k = fromIntegral (BS.index bs (k * count + i)) :: Integer
      valueAt i = foldr (\k acc -> acc * 256 + byteAt i k) 0 [0 .. width - 1]
      out = VS.create $ do
        v <- VSM.new count
        forM_ [0 .. layers - 1] $ \g -> forM_ [0 .. fxComponents - 1] $ \c -> do
          let lo = rangeArr VS.! (2 * (g * fxComponents + c))
              hi = rangeArr VS.! (2 * (g * fxComponents + c) + 1)
              base = (g * fxComponents + c) * perLayer
          foldM_ (\q cell -> do
                    let q' = (q + valueAt (base + cell)) `mod` modulus
                    VSM.write v ((g * perLayer + cell) * fxComponents + c)
                              (lo + fromIntegral q' * (hi - lo) / top)
                    pure q')
                 0 [0 .. perLayer - 1]
        pure v
      (fptr, offset, len) = VS.unsafeToForeignPtr (out :: VS.Vector Double)
  pure (BL.fromStrict (BSI.fromForeignPtr (castForeignPtr fptr) (offset * 8) (len * 8)))

-- | A table's two files, @<base>.yaml@ (its description) and @<base>.bin@
-- (its elements), @base@ a path with /. The description is written a
-- field a line, in a fixed order, lists inline (each value as JSON, which
-- YAML reads as it is).
tableFiles :: FilePath -> SavedTable -> [(FilePath, BL.ByteString)]
tableFiles base SavedTable{..} =
  [ (base ++ ".yaml", BL.concat [ field k v | (k, v) <- description ])
  , (base ++ ".bin", stData) ]
  where
    fileName = reverse (takeWhile (/= '/') (reverse base)) ++ ".bin"
    description =
      [ ("type", json stType), ("size", list (map json stSize))
      , ("origin", pair stOrigin), ("step", pair stStep)
      , ("encoding", "raw"), ("file", plainOrJson fileName)
      , ("sha256", BL8.pack (hex (SHA256.hashlazy stData))) ]
    field k v = BL.concat [k, ": ", v, "\n"]
    json :: ToJSON a => a -> BL.ByteString
    json = encode
    pair (a, b) = list [json a, json b]
    -- (a file name as it is, if YAML would read it so; else quoted)
    plainOrJson name
      | not (null name), all (\c -> isAlphaNum c || c `elem` ("_.-" :: String)) name = BL8.pack name
      | otherwise = json name
    list xs = BL.concat ["[", BL.intercalate ", " xs, "]"]

-- | The @manifest:@ entries for these tables, and their files (each
-- table's at @tables/<name>.yaml@ and @tables/<name>.bin@), to write into
-- a project's archive. One that still holds what its file did, which was in
-- an encoding only for reading (those given), is written as it was.
writeSavedTables :: EncodedTables -> SavedTables -> (Value, [(FilePath, BL.ByteString)])
writeSavedTables encodings tables =
  ( object [ "tables" .= Map.fromList [ (name, "tables/" ++ name ++ ".yaml") | name <- Map.keys tables ] ]
  , concat [ filesOf name st | (name, st) <- Map.toList tables ] )
  where
    filesOf name st = case Map.lookup name encodings of
      Just e | unchanged st e, fits name e ->
        [ ("tables/" ++ name ++ ".yaml", enDescription e), ("tables/" ++ enFile e, enBytes e) ]
      _ -> tableFiles ("tables/" ++ name) st
    unchanged st e = stType st == enType e && stSize st == enSize e && stOrigin st == enOrigin e
                     && stStep st == enStep e && hex (SHA256.hashlazy (stData st)) == enSha256 e
    -- (its file's name is its own: just a name, and not another's)
    fits name e =
      let others = [ f | (n, _) <- Map.toList tables, n /= name
                       , f <- [n ++ ".yaml", n ++ ".bin"] ++ [ enFile e' | Just e' <- [Map.lookup n encodings] ] ]
      in notElem '/' (enFile e) && enFile e /= name ++ ".yaml" && enFile e `notElem` others

hex :: BS.ByteString -> String
hex = concatMap (\w -> (if w < 16 then ('0' :) else id) (showHex w "")) . BS.unpack

-- | What the given tables hold, to save: the ones that aren't empty.
captureTables :: [(String, SomeType, Variable Table)] -> IO SavedTables
captureTables tables = fmap (Map.fromList . catMaybes) . forM tables $ \(name, SomeType ty, var) -> do
  t <- getDynamic var
  pure $ case saveTable ty t of
    Just st | tableCellCount t > 0 -> Just (name, st)
    _ -> Nothing

-- | A table of this type, to save (or Nothing, if the type isn't a
-- table's, or can't be packed).
saveTable :: TypeProxy t -> Table -> Maybe SavedTable
saveTable ty t = case ty of
  TableType _ elemTy -> do
    packed <- packTable elemTy t
    pure SavedTable
      { stType = ppType ty
      , stSize = tableDims t
      , stOrigin = tableOrigin t
      , stStep = tableStep t
      , stData = BL.fromStrict packed
      , stSha256 = Nothing
      , stEncoded = Nothing }
  _ -> Nothing

-- | Put saved tables back into the given tables, returning a warning for
-- each one that couldn't be (because the project no longer has a table by
-- that name and type, or its data doesn't fit, or isn't what its
-- description says). Each table's data is read once, into the table, checked as it
-- goes by.
applySavedTables :: [(String, SomeType, Variable Table)] -> SavedTables -> IO [String]
applySavedTables tables saved = fmap catMaybes . forM (Map.toList saved) $ \(name, st) ->
  case [ (ty, var) | (name', ty, var) <- tables, name' == name ] of
    [] -> pure (Just ("ignoring the saved table `" ++ name ++ "`, which the project no longer has"))
    ((SomeType ty, var) : _)
      | ppType ty /= stType st ->
          pure (Just ("ignoring the saved table `" ++ name ++ "`: it was saved as a "
                      ++ stType st ++ ", but it's now a " ++ ppType ty))
      | TableType _ elemTy <- ty -> loadSavedTable elemTy st >>= \case
          Left why -> pure (Just ("ignoring the saved table `" ++ name ++ "`: " ++ why))
          Right t -> Nothing <$ setValue' var t
      | otherwise -> pure (Just ("ignoring the saved table `" ++ name ++ "`, which isn't a table"))

-- | A saved table's contents, as a table of these elements (frozen), or
-- why they can't be: their data doesn't fit their size, or isn't what
-- their description says (its checksum). Its data is read once, into the
-- table, checked as it goes by.
loadSavedTable :: TypeProxy t -> SavedTable -> IO (Either String Table)
loadSavedTable elemTy st = do
  hash <- newIORef SHA256.init
  try (unpackTableChunks elemTy (stSize st) (stOrigin st) (stStep st) (stData st)
         (\chunk -> modifyIORef' hash (`SHA256.update` chunk))) >>= \case
    Left (_ :: SomeException) -> pure (Left "its data is damaged")
    Right (Left err) -> pure (Left err)
    Right (Right t) -> do
      actual <- hex . SHA256.finalize <$> readIORef hash
      if maybe False (/= actual) (stSha256 st)
        then pure (Left $ "its data isn't what its description says (its checksum doesn't match)")
        else Right t <$ freezeTable t

-- | A table's name, size, and how many bytes its data takes before
-- compression, for telling the user what saving the tables would save.
data TableSummary = TableSummary
  { tsName  :: String
  , tsSize  :: [Int]
  , tsBytes :: Int
  }
  deriving (Eq, Show)

-- | The tables that aren't empty, as 'TableSummary's.
summarizeTables :: [(String, SomeType, Variable Table)] -> IO [TableSummary]
summarizeTables tables = fmap catMaybes . forM tables $ \(name, SomeType ty, var) -> do
  t <- getDynamic var
  pure $ case ty of
    TableType _ elemTy | tableCellCount t > 0, Just n <- packedElementSize elemTy ->
      Just (TableSummary name (tableDims t) (n * tableCellCount t))
    _ -> Nothing
