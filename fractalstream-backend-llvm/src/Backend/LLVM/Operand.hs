{-# language RecursiveDo #-}
module Backend.LLVM.Operand
  ( toLLVMType
  , toLLVMPtrType
  , OperandPtr
  , Op_
  , Op(..)
  , OpParts(..)
  , opPartsList
  , opPart
  , PtrOp_
  , PtrOp(..)
  , getBooleanOp
  , getListOp
  , getIntegerOp
  , getTableOp
  , getTableSlot
  , getComplexOp
  , typedOperand
  , typedOperandPtr
  , detypeOperand
  , derefOperand
  , storeOperand
  , allocaOp
  , nullI8Ptr
  , listElemStride
  , listElemBytes
  , tupleOffsets
  , listSlot
  , listLength
  , listAlloc
  , loadListElem
  , storeListElem
  , loadElemAt
  , storeElemAt
  , ArenaState(..)
  , arenaAlloc
  , arenaAllocDyn
  , utf8Bytes
  -- * Re-exports
  , Operand
  ) where

import FractalStream.Prelude
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (ord)

import Language.Type
import Language.Value

import qualified LLVM.AST as AST
import qualified LLVM.AST.Type as AST
import qualified LLVM.AST.Typed as AST
import qualified LLVM.AST.Constant as AST
import qualified LLVM.AST.Float as AST
import LLVM.IRBuilder.Module
import LLVM.IRBuilder.Monad
import LLVM.IRBuilder.Instruction
import LLVM.IRBuilder.Constant
import LLVM.AST.Operand hiding (local)
import qualified LLVM.AST.IntegerPredicate as P
import Control.Monad.Fix

data OperandPtr :: Symbol -> FSType -> Exp *
type instance Eval (OperandPtr name t) = PtrOp t

data PtrOp_ :: (Environment, FSType) -> Exp *
type instance Eval (PtrOp_ et) = PtrOp (Ty et)

data Op_ :: (Environment, FSType) -> Exp *
type instance Eval (Op_ et) = Op (Ty et)

data Op (t :: FSType) where
  VoidOp    :: Op 'VoidT
  BooleanOp :: Operand -> Op 'BooleanT
  IntegerOp :: Operand -> Op 'IntegerT
  RealOp    :: Operand -> Op 'RealT
  ComplexOp :: Operand -> Operand -> Op 'ComplexT
  ColorOp   :: Operand -> Operand -> Operand -> Op 'ColorT
  -- | A tuple: each part's operands.
  TupleOp   :: forall ts. OpParts ts -> Op ('TupleT ts)
  -- | A list is a pointer to one block of memory (null = the empty list):
  --   bytes 0-3:  the length (i32; bytes 4-7 are padding)
  --   bytes 8+:   the elements, one every 'listElemStride' bytes.
  -- Element k (0-based) is at @8 + k * stride@; 'listSlot' gives the
  -- address 8 bytes before it, where 'loadListElem' and 'storeListElem'
  -- expect it. Lists are never changed in place.
  ListOp    :: forall t. Operand -> Op ('ListT t)
  -- | Text is a pointer to a NUL-terminated UTF-8 string, normally in the
  -- arena (see 'Backend.LLVM.Value').
  TextOp    :: Operand -> Op 'TextT
  -- | A table is a pointer to its descriptor (see "Backend.LLVM.Table").
  TableOp   :: forall n t. Operand -> Op ('TableT n t)

deriving instance (Show (Op t))

-- | A tuple's parts' operands.
data OpParts (ts :: [FSType]) where
  ONil  :: OpParts '[]
  OCons :: Op t -> OpParts ts -> OpParts (t ': ts)

deriving instance (Show (OpParts ts))

-- | One part's operand.
opPart :: Elem t ts -> OpParts ts -> Op t
opPart e ps = case e of
  Here -> case ps of OCons x _ -> x
  There e' -> case ps of OCons _ xs -> opPart e' xs

-- | Each part's operand, as something not depending on its type.
opPartsList :: (forall t. TypeProxy t -> Op t -> r) -> TypeProxies ts -> OpParts ts -> [r]
opPartsList f = curry $ \case
  (TNil, ONil) -> []
  (TCons t ts, OCons x xs) -> f t x : opPartsList f ts xs

newtype PtrOp t = PtrOp (Op t)
  deriving Show

getBooleanOp :: Op 'BooleanT -> Operand
getBooleanOp (BooleanOp x) = x

getListOp :: Op ('ListT t) -> Operand
getListOp (ListOp headPtr) = headPtr

getTableOp :: Op ('TableT n t) -> Operand
getTableOp (TableOp desc) = desc

-- | The slot (an @i8**@) holding a table variable's descriptor.
getTableSlot :: PtrOp ('TableT n t) -> Operand
getTableSlot (PtrOp (TableOp slot)) = slot

getComplexOp :: Op 'ComplexT -> (Operand, Operand)
getComplexOp (ComplexOp x y) = (x, y)

getIntegerOp :: Op 'IntegerT -> Operand
getIntegerOp (IntegerOp x) = x

storeOperand :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
             => Op t -> PtrOp t -> m ()
storeOperand op (PtrOp ptrOp) = case (op, ptrOp) of
  (VoidOp, VoidOp) -> pure ()
  (BooleanOp v, BooleanOp ptr) -> store ptr 0 v
  (IntegerOp v, IntegerOp ptr) -> store ptr 0 v
  (RealOp v, RealOp ptr) -> store ptr 0 v
  (ComplexOp x y, ComplexOp ptrX ptrY) -> do
    store ptrX 0 x
    store ptrY 0 y
  (ColorOp r g b, ColorOp ptrR ptrG ptrB) -> do
    store ptrR 0 r
    store ptrG 0 g
    store ptrB 0 b
  (TupleOp xs, TupleOp ptrs) -> go xs ptrs
    where
      go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => OpParts ts -> OpParts ts -> m ()
      go ONil ONil = pure ()
      go (OCons x rest) (OCons ptr ptrs') = storeOperand x (PtrOp ptr) >> go rest ptrs'
  (ListOp headPtr, ListOp ptrSlot) -> store ptrSlot 0 headPtr
  (TextOp v, TextOp ptr) -> store ptr 0 v
  (TableOp v, TableOp ptr) -> store ptr 0 v

detypeOperand :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
              => TypeProxy t
              -> Op t
              -> m Operand
detypeOperand _t = \case
  VoidOp       -> throwError "cannot de-type void"
  BooleanOp op -> pure op
  IntegerOp op -> pure op
  RealOp op    -> pure op
  ComplexOp x y -> do
    let zero = AST.Float (AST.Double 0.0)
    z0 <- array [zero,zero]
    z1 <- insertValue z0 x [0]
    insertValue z1 y [1]
  ColorOp r g b -> do
    let zero = AST.Int 8 0
    c0 <- array [zero,zero,zero]
    c1 <- insertValue c0 r [0]
    c2 <- insertValue c1 g [1]
    insertValue c2 b [2]
  TupleOp _ -> throwError "TODO: detypeOperand TupleOp"
  ListOp headPtr -> pure headPtr
  TextOp op -> pure op
  TableOp op -> pure op

derefOperand :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
             => PtrOp t -> m (Op t)
derefOperand (PtrOp ptrOp) = case ptrOp of
  VoidOp    -> throwError "internal error: cannot dereference void pointer"
  BooleanOp ptr -> BooleanOp <$> load ptr 0
  IntegerOp ptr -> IntegerOp <$> load ptr 0
  RealOp ptr    -> RealOp <$> load ptr 0
  ComplexOp ptrX ptrY -> do
    ComplexOp <$> load ptrX 0
              <*> load ptrY 0
  ColorOp ptrR ptrG ptrB -> do
    ColorOp <$> load ptrR 0
            <*> load ptrG 0
            <*> load ptrB 0
  TupleOp ptrs -> TupleOp <$> go ptrs
    where
      go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => OpParts ts -> m (OpParts ts)
      go ONil = pure ONil
      go (OCons ptr rest) = OCons <$> derefOperand (PtrOp ptr) <*> go rest
  ListOp ptrSlot -> ListOp <$> load ptrSlot 0
  TextOp ptr -> TextOp <$> load ptr 0
  TableOp ptr -> TableOp <$> load ptr 0

-- | Get the LLVM function argument type corresponding to
-- a FractalStream type.
toLLVMType :: forall t. TypeProxy t -> AST.Type
toLLVMType = \case
  VoidType       -> AST.void
  BooleanType    -> AST.i1
  IntegerType    -> AST.i32
  RealType       -> AST.double
  ComplexType    -> AST.ptr (AST.ArrayType 2 AST.double)
  RationalType   -> AST.ptr (AST.ArrayType 2 AST.i32)
  TupleType ts   -> AST.ptr (AST.StructureType False (typeProxiesList toLLVMType ts))
  ColorType      -> AST.ptr (AST.ArrayType 3 AST.i8)
  ImageType      -> AST.i32
  -- A list is passed as an i8* pointing to its block (null = empty list).
  ListType {}    -> AST.ptr AST.i8
  TableType {}   -> AST.ptr AST.i8
  TextType       -> AST.ptr AST.i8

toLLVMPtrType :: forall t. TypeProxy t -> AST.Type
toLLVMPtrType = \case
  VoidType       -> AST.ptr AST.void
  BooleanType    -> AST.ptr AST.i1
  IntegerType    -> AST.ptr AST.i32
  RealType       -> AST.ptr AST.double
  ComplexType    -> AST.ptr (AST.ArrayType 2 AST.double)
  RationalType   -> AST.ptr (AST.ArrayType 2 AST.i32)
  TupleType ts   -> AST.ptr (AST.StructureType False (typeProxiesList toLLVMType ts))
  ColorType      -> AST.ptr (AST.ArrayType 3 AST.i8)
  ImageType      -> AST.ptr AST.i32
  -- A list slot holds a single i8* (the head pointer).
  ListType {}    -> AST.ptr (AST.ptr AST.i8)
  TableType {}   -> AST.ptr (AST.ptr AST.i8)
  TextType       -> AST.ptr (AST.ptr AST.i8)

allocaOp :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
         => TypeProxy t
         -> m (PtrOp t)
allocaOp = \case
  VoidType -> pure (PtrOp VoidOp)
  BooleanType -> PtrOp . BooleanOp <$> alloca AST.i1  Nothing 0
  IntegerType -> PtrOp . IntegerOp <$> alloca AST.i32 Nothing 0
  RealType    -> PtrOp . RealOp    <$> alloca AST.double Nothing 0
  ComplexType -> PtrOp <$> (ComplexOp <$> alloca AST.double Nothing 0
                                       <*> alloca AST.double Nothing 0)
  ColorType   -> PtrOp <$> (ColorOp <$> alloca AST.i8 Nothing 0
                                     <*> alloca AST.i8 Nothing 0
                                     <*> alloca AST.i8 Nothing 0)
  TupleType ts -> PtrOp . TupleOp <$> go ts
    where
      go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => TypeProxies ts -> m (OpParts ts)
      go TNil = pure ONil
      go (TCons t rest) = do
        PtrOp ptr <- allocaOp t
        OCons ptr <$> go rest

  ListType _ -> do
    -- Allocate a stack slot that holds an i8* (the head pointer).
    ptrSlot <- alloca (AST.ptr AST.i8) Nothing 0
    store ptrSlot 0 nullI8Ptr
    pure (PtrOp (ListOp ptrSlot))

  TextType -> do
    slot <- alloca (AST.ptr AST.i8) Nothing 0
    store slot 0 nullI8Ptr
    pure (PtrOp (TextOp slot))

  TableType _ _ -> do
    slot <- alloca (AST.ptr AST.i8) Nothing 0
    store slot 0 nullI8Ptr
    pure (PtrOp (TableOp slot))

  ty -> throwError ("Unhandled type in LLVM backend: " ++ showType ty)

typedOperandPtr :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
                => TypeProxy t
                -> Operand
                -> m (PtrOp t)
typedOperandPtr t op = do
  opTy <- AST.typeOf op >>= either throwError pure
  if opTy /= toLLVMPtrType t
    then throwError "internal error: mismatched type in typedOperandPtr"
    else case t of
           VoidType    -> pure (PtrOp VoidOp)
           BooleanType -> pure (PtrOp (BooleanOp op))
           IntegerType -> pure (PtrOp (IntegerOp op))
           RealType    -> pure (PtrOp (RealOp op))
           ComplexType ->
             PtrOp <$> (ComplexOp <$> gep op[int32 0, int32 0]
                                  <*> gep op[int32 0, int32 1])
           ColorType   ->
             PtrOp <$> (ColorOp <$> gep op[int32 0, int32 0]
                                <*> gep op[int32 0, int32 1]
                                <*> gep op[int32 0, int32 2])
           TextType -> pure (PtrOp (TextOp op))
           ListType _ -> pure (PtrOp (ListOp op))
           TableType _ _ -> pure (PtrOp (TableOp op))
           -- (a tuple of parts each passed as a pointer: the struct holds
           -- their pointers)
           TupleType ts -> do
             p <- load op 0
             let go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => Word32 -> TypeProxies ts -> m (OpParts ts)
                 go _ TNil = pure ONil
                 go k (TCons t' rest) = do
                   x <- extractValue p [k]
                   PtrOp a <- typedOperandPtr t' x
                   OCons a <$> go (k + 1) rest
             PtrOp . TupleOp <$> go 0 ts
           _ -> throwError "TODO: typedOperandPtr"

typedOperand :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
             => TypeProxy t
             -> Operand
             -> m (Op t)
typedOperand t op = do
  opTy <- AST.typeOf op >>= either throwError pure
  if opTy /= toLLVMType t
    then throwError "internal error: mismatched type in typedOperand"
    else case t of
           VoidType    -> pure VoidOp
           BooleanType -> pure (BooleanOp op)
           IntegerType -> pure (IntegerOp op)
           RealType    -> pure (RealOp op)
           ComplexType -> do
             z <- load op 0
             ComplexOp <$> extractValue z[0]
                       <*> extractValue z[1]
           ColorType -> do
             c <- load op 0
             ColorOp <$> extractValue c[0]
                     <*> extractValue c[1]
                     <*> extractValue c[2]
           TupleType ts -> do
             p <- load op 0
             let go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => Word32 -> TypeProxies ts -> m (OpParts ts)
                 go _ TNil = pure ONil
                 go k (TCons t' rest) = do
                   x <- extractValue p [k]
                   OCons <$> typedOperand t' x <*> go (k + 1) rest
             TupleOp <$> go 0 ts

           -- The argument IS the head pointer; wrap it directly.
           ListType _ -> pure (ListOp op)
           TextType -> pure (TextOp op)
           TableType _ _ -> pure (TableOp op)
           _ -> throwError ("TODO: missing case in typedOperand for type " ++ showType t)

-- | A null i8* constant (used as the empty-list sentinel).
nullI8Ptr :: Operand
nullI8Ptr = ConstantOperand (AST.Null (AST.ptr AST.i8))

-- | Byte stride between consecutive elements of a list: the element's size,
-- rounded up to 8-byte alignment.
listElemStride :: TypeProxy t -> Int
listElemStride t = roundUp8 (listElemBytes t)

-- | The slot of a list's element @k@ (an i32, 0-based): the address 8 bytes
-- before the element, which is where 'loadListElem' and 'storeListElem'
-- want to be pointed. (So the slot of element 0 is the list itself.)
listSlot :: (MonadModuleBuilder m, MonadIRBuilder m)
         => TypeProxy t -> Operand -> Operand -> m Operand
listSlot t base k = do
  k64 <- sext k AST.i64
  off <- mul k64 (int64 (fromIntegral (listElemStride t)))
  gep base [off]

-- | A list's length (an i32): 0 for the empty list (null), else its header.
listLength :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
           => Operand -> m Operand
listLength base = mdo
  entry <- currentBlock
  isNull <- icmp P.EQ base nullI8Ptr
  condBr isNull done header
  header <- block
  p <- bitcast base (AST.ptr AST.i32)
  n <- load p 0
  headerEnd <- currentBlock
  br done
  done <- block
  phi [(int32 0, entry), (n, headerEnd)]

-- | A new list block of the given length (an i32 >= 1) in the arena, its
-- elements not yet written; null if it doesn't fit (with the overflow flag
-- set, by 'arenaAllocDyn').
listAlloc :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
          => ArenaState -> TypeProxy t -> Operand -> m Operand
listAlloc arena t n = mdo
  n64 <- sext n AST.i64
  bytes <- mul n64 (int64 (fromIntegral (listElemStride t))) >>= add (int64 8)
  base <- arenaAllocDyn arena bytes
  isNull <- icmp P.EQ base nullI8Ptr
  condBr isNull done fill
  fill <- block
  p <- bitcast base (AST.ptr AST.i32)
  store p 0 n
  br done
  done <- block
  pure base

-- | The size in bytes of a list element's data.
listElemBytes :: TypeProxy t -> Int
listElemBytes = \case
  BooleanType  -> 1
  IntegerType  -> 4
  RealType     -> 8
  ComplexType  -> 16  -- two doubles
  ColorType    -> 3
  ListType _   -> 8   -- nested list: a head pointer
  TextType     -> 8   -- a pointer to a C string
  TupleType ts -> case typeProxiesList listElemBytes ts of
    [] -> 0
    sizes -> last (tupleOffsets ts) + last sizes
  _            -> 8   -- fallback for unsupported types

-- | Where each part of a tuple element starts, relative to its first: each
-- one after the one before, rounded up to 8-byte alignment (the layout of
-- "Language.Table").
tupleOffsets :: TypeProxies ts -> [Int]
tupleOffsets ts = scanl (+) 0 (map roundUp8 (typeProxiesList listElemBytes ts))

roundUp8 :: Int -> Int
roundUp8 n = ((n + 7) `div` 8) * 8

-- | Emit LLVM IR to load an element from its slot (see 'listSlot'): the
-- element lives at byte offset 8.
loadListElem :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
             => TypeProxy t
             -> Operand     -- ^ i8*: the element's slot
             -> m (Op t)
loadListElem t nodePtr = gep nodePtr [int32 8] >>= loadElemAt t

-- | Load element data starting at the given address.
loadElemAt :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
           => TypeProxy t
           -> Operand     -- ^ i8* pointing to the element data
           -> m (Op t)
loadElemAt t elemI8 =
  case t of
    BooleanType -> do
      p <- bitcast elemI8 (AST.ptr AST.i1)
      BooleanOp <$> load p 0
    IntegerType -> do
      p <- bitcast elemI8 (AST.ptr AST.i32)
      IntegerOp <$> load p 0
    RealType -> do
      p <- bitcast elemI8 (AST.ptr AST.double)
      RealOp <$> load p 0
    ComplexType -> do
      p <- bitcast elemI8 (AST.ptr (AST.ArrayType 2 AST.double))
      xPtr <- gep p [int32 0, int32 0]
      yPtr <- gep p [int32 0, int32 1]
      ComplexOp <$> load xPtr 0 <*> load yPtr 0
    ColorType -> do
      p <- bitcast elemI8 (AST.ptr (AST.ArrayType 3 AST.i8))
      rPtr <- gep p [int32 0, int32 0]
      gPtr <- gep p [int32 0, int32 1]
      bPtr <- gep p [int32 0, int32 2]
      ColorOp <$> load rPtr 0 <*> load gPtr 0 <*> load bPtr 0
    ListType _ -> do
      p <- bitcast elemI8 (AST.ptr (AST.ptr AST.i8))
      ListOp <$> load p 0
    TextType -> do
      p <- bitcast elemI8 (AST.ptr (AST.ptr AST.i8))
      TextOp <$> load p 0
    TupleType ts ->
      let go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => [Int] -> TypeProxies ts -> m (OpParts ts)
          go _ TNil = pure ONil
          go (o : offs) (TCons a rest) = do
            partI8 <- gep elemI8 [int32 (fromIntegral o)]
            OCons <$> loadElemAt a partI8 <*> go offs rest
          go [] (TCons _ _) = throwError "internal error: a tuple part without an offset"
      in TupleOp <$> go (tupleOffsets ts) ts
    _ -> throwError ("loadListElem: unsupported element type " ++ showType t)

-- | Write an element into its slot (see 'listSlot'), at byte offset 8.
-- Mirror image of 'loadListElem'.
storeListElem :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
              => TypeProxy t
              -> Operand   -- ^ i8*: the element's slot
              -> Op t
              -> m ()
storeListElem t nodePtr op = do
  elemI8 <- gep nodePtr [int32 8]
  storeElemAt t elemI8 op

-- | Store element data starting at the given address.
storeElemAt :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
            => TypeProxy t
            -> Operand   -- ^ i8* pointing to the element data
            -> Op t
            -> m ()
storeElemAt t elemI8 op =
  case (t, op) of
    (BooleanType, BooleanOp v) -> do
      p <- bitcast elemI8 (AST.ptr AST.i1)
      store p 0 v
    (IntegerType, IntegerOp v) -> do
      p <- bitcast elemI8 (AST.ptr AST.i32)
      store p 0 v
    (RealType, RealOp v) -> do
      p <- bitcast elemI8 (AST.ptr AST.double)
      store p 0 v
    (ComplexType, ComplexOp x y) -> do
      p <- bitcast elemI8 (AST.ptr (AST.ArrayType 2 AST.double))
      xPtr <- gep p [int32 0, int32 0]
      yPtr <- gep p [int32 0, int32 1]
      store xPtr 0 x
      store yPtr 0 y
    (ColorType, ColorOp r g b) -> do
      p <- bitcast elemI8 (AST.ptr (AST.ArrayType 3 AST.i8))
      rPtr <- gep p [int32 0, int32 0]
      gPtr <- gep p [int32 0, int32 1]
      bPtr <- gep p [int32 0, int32 2]
      store rPtr 0 r
      store gPtr 0 g
      store bPtr 0 b
    (ListType _, ListOp headPtr) -> do
      p <- bitcast elemI8 (AST.ptr (AST.ptr AST.i8))
      store p 0 headPtr
    (TextType, TextOp str) -> do
      p <- bitcast elemI8 (AST.ptr (AST.ptr AST.i8))
      store p 0 str
    (TupleType ts, TupleOp xs) ->
      let go :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m) => [Int] -> TypeProxies ts -> OpParts ts -> m ()
          go _ TNil ONil = pure ()
          go (o : offs) (TCons a rest) (OCons x xs') = do
            partI8 <- gep elemI8 [int32 (fromIntegral o)]
            storeElemAt a partI8 x
            go offs rest xs'
          go [] (TCons _ _) _ = throwError "internal error: a tuple part without an offset"
      in go (tupleOffsets ts) ts xs
    _ -> throwError ("storeListElem: unsupported type " ++ showType t)

-- | Arena state threaded through LLVM IR generation for dynamic list allocation.
-- The arena is a flat byte buffer; a bump pointer is advanced on each allocation
-- and reset to the base at the start of each pixel/subsample computation.
-- asOverflowFlag is an i1* stack slot set to 1 on the first failed allocation;
-- checked after compileCode to render the pixel magenta (or, in a tool, to
-- rerun it with a bigger arena).
data ArenaState = ArenaState
  { asBumpAlloca   :: Operand  -- ^ i8** stack slot holding the current bump pointer
  , asArenaEnd     :: Operand  -- ^ i8* constant end of the arena (base + capacity)
  , asOverflowFlag :: Operand  -- ^ i1* stack slot; set to 1 on overflow
  , asIndexError   :: Operand  -- ^ i1* stack slot; set to 1 when a list is
                               --   indexed out of range (a viewer renders
                               --   the pixel magenta, a tool fails)
  , asEmptyText    :: Operand  -- ^ i8* to a constant empty string, used as
                               --   the value of any text that didn't fit
  , asTextFormat   :: Maybe Operand
    -- ^ The host's number formatter, a function pointer of type
    -- @i32 (i8 tag, double x, double y, i8* buf, i32 capacity)@ that writes
    -- the text form of an integer (tag 0), real (1), or complex number (2)
    -- into @buf@. Only tool handlers have one.
  , asAutocolor    :: Maybe (Operand, Operand)
    -- ^ The host's autocolor lookup (@fs_ac_lookup@, see "Actor.Autocolor"),
    -- a function pointer of type
    -- @i32 (i8* dir, i8 mode, i32 group, double x, double y)@ returning the
    -- color as @0x00RRGGBB@, and the @dir@ to give it. Viewers and tool
    -- handlers have one.
  , asTables       :: Maybe (Operand, Operand, Operand, Operand)
    -- ^ The host's table callbacks, @new@, @thaw@, @resize@ and @copy@
    -- (see "Backend.LLVM.Table"). Only tool handlers have them.
  , asCancel       :: Maybe (Operand, Operand)
    -- ^ A tool handler's cancel flag (an @i8*@, nonzero once the run
    -- should stop; see 'Actor.Event.CancelFlag'), and its status byte
    -- (an @i8*@), whose bit 2 says that it stopped. Only tool handlers
    -- have them; every loop checks the flag ('checkCancelled').
  }

-- | Emit inline bump-allocation of 'size' bytes (must be a multiple of 8).
-- Returns the allocated i8* on success; returns null on overflow and sets the
-- overflow flag in ArenaState. Callers MUST null-check the result and bail out
-- of list construction on overflow (see the builders in Backend.LLVM.Value).
arenaAlloc :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
           => ArenaState
           -> Int        -- ^ compile-time byte count (multiple of 8)
           -> m Operand
arenaAlloc ArenaState{..} size = mdo
  bump    <- load asBumpAlloca 0
  newBump <- gep bump [int32 (fromIntegral size)]
  overflow <- icmp P.UGT newBump asArenaEnd
  condBr overflow overflowBb okBb

  okBb <- block
  store asBumpAlloca 0 newBump
  br mergeBb

  overflowBb <- block
  store asOverflowFlag 0 (bit 1)  -- signal overflow
  br mergeBb

  mergeBb <- block
  phi [(bump, okBb), (nullI8Ptr, overflowBb)]

-- | Like 'arenaAlloc', but for a byte count only known at run time (an
-- i64), which is rounded up to a multiple of 8.
arenaAllocDyn :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
              => ArenaState
              -> Operand    -- ^ i64 byte count
              -> m Operand
arenaAllocDyn ArenaState{..} size = mdo
  rounded <- add size (int64 7) >>= \s7 -> LLVM.IRBuilder.Instruction.and s7 (int64 (-8))
  bump    <- load asBumpAlloca 0
  newBump <- gep bump [rounded]
  overflow <- icmp P.UGT newBump asArenaEnd
  condBr overflow overflowBb okBb

  okBb <- block
  store asBumpAlloca 0 newBump
  br mergeBb

  overflowBb <- block
  store asOverflowFlag 0 (bit 1)  -- signal overflow
  br mergeBb

  mergeBb <- block
  phi [(bump, okBb), (nullI8Ptr, overflowBb)]

-- | The UTF-8 encoding of a string.
utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap (encode . ord)
  where
    encode c
      | c < 0x80    = [fromIntegral c]
      | c < 0x800   = [0xC0 .|. hi 6 c, cont 0 c]
      | c < 0x10000 = [0xE0 .|. hi 12 c, cont 6 c, cont 0 c]
      | otherwise   = [0xF0 .|. hi 18 c, cont 12 c, cont 6 c, cont 0 c]
    hi n c = fromIntegral (c `shiftR` n)
    cont n c = 0x80 .|. (fromIntegral (c `shiftR` n) .&. 0x3F)
