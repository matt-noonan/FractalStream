{-# language RecursiveDo, OverloadedStrings, RankNTypes, ScopedTypeVariables #-}
{-# options_ghc -Wno-incomplete-uni-patterns #-}
module Backend.LLVM.Code
  ( compile
  , compileRenderer'
  , compileToolHandler
  , DrawVTable(..)
  , toolInOut
  ) where

import FractalStream.Prelude

import Actor.Viewer

import Backend.LLVM.Operand
import Backend.LLVM.Table
import Backend.LLVM.Value

import qualified LLVM.AST as AST
import qualified LLVM.AST.Type as AST
import qualified LLVM.AST.Constant as AC
import qualified LLVM.AST.Global as G
import qualified LLVM.AST.Linkage as L
import qualified LLVM.AST.Visibility as V
import qualified LLVM.AST.AddrSpace as AS
import LLVM.IRBuilder.Module
import LLVM.IRBuilder.Instruction
import LLVM.IRBuilder.Monad
import qualified LLVM.IRBuilder.Constant as C
import qualified LLVM.AST.IntegerPredicate as P

import Control.Monad.Fix


import Language.Type
import Language.Code
import Language.Draw
import Data.Indexed.Functor
import Data.Color (colorToRGB, grey)

toParameterList :: EnvironmentProxy env -> [(AST.Type, ParameterName)]
toParameterList = \case
  EmptyEnvProxy -> []
  BindingProxy name t env ->
    (toLLVMType t, ParameterName (fromString (symbolVal name))) : toParameterList env

-- | Compile a closed 'Code' block into a standalone kernel function that
-- takes @env@'s bindings as arguments and writes the value a chosen
-- @output@ binding holds once the code finishes through an out-pointer
-- (matching 'Backend.LLVM.invoke'\'s calling convention). Unlike
-- 'compileToolHandler'\/'compileRenderer'', the scratch arena list\/array
-- allocations need is a fixed-size buffer local to the generated
-- function (`alloca`\'d once per call) rather than supplied by the
-- caller -- there's no per-pixel\/per-event loop here resetting it, and
-- no caller-side arena pool to plumb through, so a generous flat buffer
-- is simplest. Draw commands aren't supported (no 'DrawVTable' to call
-- into). Used by "Backend.LLVM"'s @withCompiledCode@, itself only used
-- by tests.
compile :: forall env output t
         . (KnownEnvironment env, KnownSymbol output, KnownType t
           , Required output env ~ t)
        => Proxy output
        -> TypeProxy t
        -> Code env
        -> Either String AST.Module
compile _ outputTy code = runExcept $
  buildModuleT "compiled code" $ do
    let retParam = (toLLVMPtrType outputTy, NoParameterName)
        params   = toParameterList (envProxy (Proxy @env))
    function "kernel" (retParam : params) AST.void $ \(retArg : rawArgs) -> do
      getExtern <- getGetExtern
      retPtr <- typedOperandPtr outputTy retArg
      args <- allocaArgs (envProxy (Proxy @env)) rawArgs

      -- A 64 KiB scratch arena, local to this call, for any list/array
      -- allocation 'code' happens to do.
      arenaBuf <- alloca (AST.ArrayType 65536 AST.i8) Nothing 0
      arenaBase <- bitcast arenaBuf (AST.ptr AST.i8)
      bumpAlloca <- alloca (AST.ptr AST.i8) Nothing 0
      store bumpAlloca 0 arenaBase
      arenaEnd <- gep arenaBase [C.int32 65536]
      overflowFlag <- alloca AST.i1 Nothing 0
      store overflowFlag 0 (C.bit 0)
      indexError <- alloca AST.i1 Nothing 0
      store indexError 0 (C.bit 0)
      emptyText <- emptyTextGlobal
      let arenaState = ArenaState bumpAlloca arenaEnd overflowFlag indexError emptyText Nothing Nothing Nothing Nothing

      runReaderT (compileCode getExtern arenaState Nothing code) args
      rv <- derefOperand (getBinding args (bindingEvidence @output @t @env))
      storeOperand rv retPtr
      retVoid

{-
type RenderEnv env =
  (  '("#blockSize", 'IntegerT)
  ': '("#subsamples", 'IntegerT)
  ': '("#dz", 'ComplexT)
  ': env )

compileRenderer :: forall env
                 . ( KnownEnvironment (RenderEnv env)
                   , KnownEnvironment env
                   , Required "x" env ~ 'RealT
                   , NotPresent "x" (env `Without` "x")
                   , Required "y" env ~ 'RealT
                   , NotPresent "y" (env `Without` "y")
                   , Required "color" env ~ 'ColorT
                   , NotPresent "color" (env `Without` "color")
                   )
                => Code env
                -> Either String AST.Module
compileRenderer code = runExcept $
  buildModuleT "compiled rendering kernel" $ do
    let retParam = (toLLVMPtrType ColorType, NoParameterName)
        params   = toParameterList (envProxy (Proxy @(RenderEnv env)))
        pfX = bindingEvidence @"x" @'RealT @env
        pfY = bindingEvidence @"y" @'RealT @env
        pfOutput = bindingEvidence @"color" @'ColorT @env
    function "kernel" (retParam : params) AST.void $ \(retPtr : blockSizeArg : subsamplesArg : dzArg : rawArgs) -> do
      getExtern <- getGetExtern
      traceM ("ok... retPtr = " ++ show retPtr)
      blockSizePtr <- allocaArg IntegerType blockSizeArg `named` "set up environment"
      subsamplesPtr <- allocaArg IntegerType subsamplesArg
      dzPtr <- allocaArg ComplexType dzArg
      args <- allocaArgs (envProxy (Proxy @env)) rawArgs
      mdo

        x0 <- derefOperand (getBinding args pfX) >>= \case
          RealOp v -> pure v
        y0 <- derefOperand (getBinding args pfY) >>= \case
          RealOp v -> pure v
        (dx, dy) <- derefOperand dzPtr >>= \case
          ComplexOp vx vy -> pure (vx, vy)
        blockSize <- derefOperand blockSizePtr >>= \case
          IntegerOp v -> pure v
        subsamples <- derefOperand subsamplesPtr >>= \case
          IntegerOp v -> pure v
        indexPtr <- alloca AST.i32 Nothing 0 `named` "set up loop variables"
        iPtr <- alloca AST.i32 Nothing 0
        jPtr <- alloca AST.i32 Nothing 0
        kPtr <- alloca AST.i32 Nothing 0
        xPtr <- alloca AST.double Nothing 0
        yPtr <- alloca AST.double Nothing 0

        -- index = 0;
        -- y = 0;
        -- for (i = 0; i < blockSize; ++i) {
        store indexPtr 0 (C.int32 0) `named` "initialize i loop"
        store yPtr 0 y0
        store iPtr 0 (C.int32 0)
        br pixelLoopY

        pixelLoopY <- block `named` "initialize j loop"

        --     x = 0;
        --     for (j = 0; j < blockSize; ++j) {
        store xPtr 0 x0
        store jPtr 0 (C.int32 0)
        br pixelLoopX

        pixelLoopX <- block `named` "initialize pixel loop"

        --       color_acc = (0,0,0);
        accR <- alloca AST.i32 Nothing 0
        accG <- alloca AST.i32 Nothing 0
        accB <- alloca AST.i32 Nothing 0
        store accR 0 (C.int32 0)
        store accG 0 (C.int32 0)
        store accB 0 (C.int32 0)
        store kPtr 0 (C.int32 0)
        br subsampleLoop

        --       for (k = 0; k < subsamples; ++k) {
        subsampleLoop <- block `named` "body of pixel loop"

        --           color_acc += user_kernel(x, y, ...);
        do
          xVal <- load xPtr 0
          yVal <- load yPtr 0
          -- FIXME: add in subdivided dx and dy for subsamples
          storeOperand (RealOp xVal) (getBinding args pfX)
          storeOperand (RealOp yVal) (getBinding args pfY)

          -- Allocate a color pointer, pass in to compileCode,
          -- read components out into cr0, cg0, cb0
          runReaderT (compileCode getExtern code) args
          (cr0, cg0, cb0) <- case getBinding args pfOutput of
            PtrOp (ColorOp outputR outputG outputB) ->
              (,,) <$> load outputR 0 <*> load outputG 0 <*> load outputB 0

          cr <- zext cr0 AST.i32
          cg <- zext cg0 AST.i32
          cb <- zext cb0 AST.i32
          do
            tmp1 <- load accR 0
            tmp2 <- add tmp1 cr
            store accR 0 tmp2
          do
            tmp1 <- load accG 0
            tmp2 <- add tmp1 cg
            store accG 0 tmp2
          do
            tmp1 <- load accB 0
            tmp2 <- add tmp1 cb
            store accB 0 tmp2
          do
            tmp1 <- load kPtr 0
            k <- add tmp1 (C.int32 1)
            store kPtr 0 k
            continue <- icmp P.ULT k subsamples
            condBr continue subsampleLoop exitSubsampleLoop

        --       }
        --       output[index++] = color_acc / subsamples;
        exitSubsampleLoop <- block `named` "exit pixel loop"
        do
          index <- load indexPtr 0
          do
            c <- load accR 0
            c' <- udiv c subsamples -- TODO: use log2(subsamples) and a shift?
            outPtr <- gep retPtr [C.int32 0, index]
            c'' <- trunc c' AST.i8
            store outPtr 0 c''
          do
            c <- load accG 0
            c' <- udiv c subsamples -- TODO: use log2(subsamples) and a shift?
            index' <- add index (C.int32 1)
            outPtr <- gep retPtr [C.int32 0, index']
            c'' <- trunc c' AST.i8
            store outPtr 0 c''
          do
            c <- load accB 0
            c' <- udiv c subsamples -- TODO: use log2(subsamples) and a shift?
            index' <- add index (C.int32 2)
            outPtr <- gep retPtr [C.int32 0, index']
            c'' <- trunc c' AST.i8
            store outPtr 0 c''

          index' <- add index (C.int32 3)
          store indexPtr 0 index'
        do -- x += dx
          tmp1 <- load xPtr 0
          tmp2 <- fadd tmp1 dx
          store xPtr 0 tmp2
        do -- j += 1
          tmp1 <- load jPtr 0
          tmp2 <- add tmp1 (C.int32 1)
          store jPtr 0 tmp2
          j <- load jPtr 0
          continue <- icmp P.ULT j blockSize
          condBr continue pixelLoopX exitPixelLoopX

        --    } // end j/x loop
        exitPixelLoopX <- block `named` "exit j loop"
        do -- y -= dy
          tmp1 <- load yPtr 0
          tmp2 <- fsub tmp1 dy
          store yPtr 0 tmp2
        do -- i += 1
          tmp1 <- load iPtr 0
          tmp2 <- add tmp1 (C.int32 1)
          store iPtr 0 tmp2
          i <- load iPtr 0
          continue <- icmp P.ULT i blockSize
          condBr continue pixelLoopY exitPixelLoopY

        -- } // end i/y loop
        exitPixelLoopY <- block `named` "exit i loop"
        retVoid
-}

type RenderEnv' env =
  (  '(InternalBlockWidth,  'IntegerT)
  ': '(InternalBlockHeight, 'IntegerT)
  ': '(InternalSubsamples,  'IntegerT)
  ': ViewerEnv env )

type InternalBlockWidth  = "[llvm internal argument] #blockWidth"
type InternalBlockHeight = "[llvm internal argument] #blockHeight"
type InternalSubsamples  = "[llvm internal argument] #subsamples"

assertAbsent :: forall name env a. (KnownSymbol name)
             => Proxy name
             -> EnvironmentProxy env
             -> (NotPresent name env => Except String a)
             -> Except String a
assertAbsent name env action = case lookupEnv' name env of
    Absent' pf -> recallIsAbsent pf action
    _ -> throwError ("INTERNAL ERROR: llvm-internal argument `" ++ symbolVal name ++ "` re-defined.")

compileRenderer' :: forall env
                 . KnownEnvironment env
                => AST.Name
                -> Code (ViewerEnv env)
                -> Either String AST.Module
compileRenderer' name code = runExcept $
  assertAbsent (Proxy @InternalBlockWidth)  (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalBlockHeight) (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalSubsamples)  (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalX)           (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalY)           (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalDX)          (envProxy (Proxy @env)) $
  assertAbsent (Proxy @InternalDY)          (envProxy (Proxy @env)) $
  assertAbsent (Proxy @"color")             (envProxy (Proxy @env)) $
  buildModuleT "compiled rendering kernel" $ do
    let retParam     = (toLLVMPtrType ColorType, NoParameterName)
        allEnvParams = toParameterList (envProxy (Proxy @(RenderEnv' env)))
        -- RenderEnv' env = blockWidth ': blockHeight ': subsamples ': ViewerEnv env
        -- First 3 params are the internal render args; the rest are ViewerEnv.
        (internalRenderParams, viewerEnvParams) = splitAt 3 allEnvParams
        arenaParams  = [ (AST.ptr AST.i8, ParameterName "#arenaPtr")
                       , (AST.i32,        ParameterName "#arenaSize")
                       , (AST.ptr AST.i8, ParameterName "#issuesOut")
                       , (AST.ptr AST.i8, ParameterName "#autocolor")
                       , (AST.ptr AST.i8, ParameterName "#autocolorDir")
                       -- how far apart the pixels are (InternalDX and
                       -- InternalDY are the pixel size the code sees,
                       -- which needn't be the same: see 'vaPixel')
                       , (AST.double,     ParameterName "#stepX")
                       , (AST.double,     ParameterName "#stepY")
                       -- where the block's first pixel is in the image:
                       -- a pixel's point is the image's origin (x0, y0)
                       -- plus its index in the image times the step
                       -- (see 'vaOffset')
                       , (AST.i32,        ParameterName "#offsetX")
                       , (AST.i32,        ParameterName "#offsetY") ]
        params       = internalRenderParams ++ arenaParams ++ viewerEnvParams
        pfX      = bindingEvidence @InternalX   @'RealT  @(ViewerEnv env)
        pfY      = bindingEvidence @InternalY   @'RealT  @(ViewerEnv env)
        pfOutput = bindingEvidence @"color"     @'ColorT @(ViewerEnv env)
    function name (retParam : params) AST.void $ \allArgs -> do
      let (retPtr : blockWidthArg : blockHeightArg : subsamplesArg
                  : arenaPtrArg : arenaSizeArg : issuesOutArg : autocolorArg : autocolorDirArg
                  : dx : dy : offsetX : offsetY
                  : rawArgs) = allArgs
      getExtern <- getGetExtern
      mdo

        _entry <- block `named` "set up environment"
        blockWidthPtr  <- allocaArg IntegerType blockWidthArg
        blockHeightPtr <- allocaArg IntegerType blockHeightArg
        subsamplesPtr  <- allocaArg IntegerType subsamplesArg

        -- Arena setup: bumpAlloca tracks the current allocation position.
        -- arenaEnd is constant = arenaBase + arenaSize.
        -- overflowFlag is reset per subsample and set by arenaAlloc on overflow.
        bumpAlloca <- alloca (AST.ptr AST.i8) Nothing 0
        store bumpAlloca 0 arenaPtrArg
        arenaEnd <- gep arenaPtrArg [arenaSizeArg]
        overflowFlag <- alloca AST.i1 Nothing 0
        store overflowFlag 0 (C.bit 0)
        indexError <- alloca AST.i1 Nothing 0
        store indexError 0 (C.bit 0)
        -- Whether any subsample in this block overflowed, or indexed a list
        -- out of range; reported to the host through #issuesOut.
        anyOverflow <- alloca AST.i1 Nothing 0
        store anyOverflow 0 (C.bit 0)
        anyIndexError <- alloca AST.i1 Nothing 0
        store anyIndexError 0 (C.bit 0)
        emptyText <- emptyTextGlobal
        autocolorF <- bitcast autocolorArg autocolorFnType
        let arenaState = ArenaState bumpAlloca arenaEnd overflowFlag indexError emptyText Nothing
                                    (Just (autocolorF, autocolorDirArg)) Nothing Nothing

        args <- allocaArgs (envProxy (Proxy @(ViewerEnv env))) rawArgs
        x0 <- derefOperand (getBinding args pfX)  >>= \case RealOp v -> pure v
        y0 <- derefOperand (getBinding args pfY)  >>= \case RealOp v -> pure v
        blockWidth  <- derefOperand blockWidthPtr  >>= \case IntegerOp v -> pure v
        blockHeight <- derefOperand blockHeightPtr >>= \case IntegerOp v -> pure v
        subsamples  <- derefOperand subsamplesPtr  >>= \case IntegerOp v -> pure v
        indexPtr      <- alloca AST.i32 Nothing 0 `named` "set up loop indices"
        iPtr <- alloca AST.i32 Nothing 0
        jPtr <- alloca AST.i32 Nothing 0
        kPtr <- alloca AST.i32 Nothing 0
        br beginLoops

        beginLoops <- block `named` "begin i loop"
        store indexPtr 0 (C.int32 0)
        store iPtr 0 (C.int32 0)
        br pixelLoopY

        pixelLoopY <- block `named` "begin j loop"
        store jPtr 0 (C.int32 0)
        br pixelLoopX

        pixelLoopX <- block `named` "begin k loop"

        -- To paraphrase the LLVM reference, `stacksave` only stores a pointer
        -- to the current stack position, and the `stackrestore` later only
        -- returns the stack to the saved position. It should be analogous to
        -- an arena reset (so it should cost almost nothing).
        --
        -- (https://releases.llvm.org/12.0.1/docs/LangRef.html#int-stacksave)
        --
        -- Not doing this would incur a memory cost proportional to the number
        -- of pixels, which was enough to make the SaddleDrop script crash.
        --
        -- Loop counters and the argument context are
        -- allocated in the entry block, so the restore does not disturb them.
        --
        -- The less brittle alternative would be to hoist all allocations to
        -- the entry block (since we know how many we need at compile time).

        pixelStack <- call (getExtern "stacksave") []
        accR <- alloca AST.i32 Nothing 0
        accG <- alloca AST.i32 Nothing 0
        accB <- alloca AST.i32 Nothing 0
        store accR 0 (C.int32 0)
        store accG 0 (C.int32 0)
        store accB 0 (C.int32 0)
        store kPtr 0 (C.int32 0)

        br subsampleLoop

        subsampleLoop <- block `named` "k loop body"
        do
          -- (the pixel's point: the image's origin plus its index in the
          -- image times the step, not stepped to; see 'vaOffset')
          jv <- load jPtr 0
          iv <- load iPtr 0
          xIndex <- add offsetX jv >>= (`sitofp` AST.double)
          yIndex <- add offsetY iv >>= (`sitofp` AST.double)
          xVal <- fmul xIndex dx >>= fadd x0
          yVal <- fmul yIndex dy >>= fsub y0
          storeOperand (RealOp xVal) (getBinding args pfX)
          storeOperand (RealOp yVal) (getBinding args pfY)

          -- Reset the arena at the start of each subsample so each pixel's
          -- dynamic list allocations are independent.
          store bumpAlloca 0 arenaPtrArg
          store overflowFlag 0 (C.bit 0)
          store indexError 0 (C.bit 0)

          -- Start each subsample with `color` set to grey, as the pure backend
          -- does; otherwise a pixel the script leaves uncolored would get the
          -- previous subsample's color.
          case getBinding args pfOutput of
            PtrOp (ColorOp outputR outputG outputB) -> do
              let (greyR, greyG, greyB) = colorToRGB grey
              store outputR 0 (C.int8 (fromIntegral greyR))
              store outputG 0 (C.int8 (fromIntegral greyG))
              store outputB 0 (C.int8 (fromIntegral greyB))

          runReaderT (compileCode getExtern arenaState Nothing code) args
          ovf <- load overflowFlag 0
          bad <- load indexError 0
          load anyOverflow 0 >>= LLVM.IRBuilder.Instruction.or ovf >>= store anyOverflow 0
          load anyIndexError 0 >>= LLVM.IRBuilder.Instruction.or bad >>= store anyIndexError 0
          overflowed <- LLVM.IRBuilder.Instruction.or ovf bad
          (cr0, cg0, cb0) <- case getBinding args pfOutput of
            PtrOp (ColorOp outputR outputG outputB) ->
              (,,) <$> load outputR 0 <*> load outputG 0 <*> load outputB 0
          -- On arena overflow or a bad list index, render the pixel magenta
          -- so it's visually obvious.
          cr0' <- select overflowed (C.int8 255) cr0
          cg0' <- select overflowed (C.int8 0)   cg0
          cb0' <- select overflowed (C.int8 255) cb0

          cr <- zext cr0' AST.i32
          cg <- zext cg0' AST.i32
          cb <- zext cb0' AST.i32
          do
            tmp1 <- load accR 0
            tmp2 <- add tmp1 cr
            store accR 0 tmp2
          do
            tmp1 <- load accG 0
            tmp2 <- add tmp1 cg
            store accG 0 tmp2
          do
            tmp1 <- load accB 0
            tmp2 <- add tmp1 cb
            store accB 0 tmp2
          do
            tmp1 <- load kPtr 0
            k <- add tmp1 (C.int32 1)
            store kPtr 0 k
            continue <- icmp P.ULT k subsamples
            condBr continue subsampleLoop exitSubsampleLoop

        exitSubsampleLoop <- block `named` "end k loop"
        do
          index <- load indexPtr 0
          do
            c <- load accR 0
            c' <- udiv c subsamples
            outPtr <- gep retPtr [C.int32 0, index]
            c'' <- trunc c' AST.i8
            store outPtr 0 c''
          do
            c <- load accG 0
            c' <- udiv c subsamples
            index' <- add index (C.int32 1)
            outPtr <- gep retPtr [C.int32 0, index']
            c'' <- trunc c' AST.i8
            store outPtr 0 c''
          do
            c <- load accB 0
            c' <- udiv c subsamples
            index' <- add index (C.int32 2)
            outPtr <- gep retPtr [C.int32 0, index']
            c'' <- trunc c' AST.i8
            store outPtr 0 c''

          index' <- add index (C.int32 3)
          store indexPtr 0 index'

        -- Release this pixel's stack. This has to come after the accumulators
        -- above have been read and written out (because they will be cleared).

        _ <- call (getExtern "stackrestore") [(pixelStack, [])]
        do -- j += 1
          tmp1 <- load jPtr 0
          tmp2 <- add tmp1 (C.int32 1)
          store jPtr 0 tmp2
          j <- load jPtr 0
          continue <- icmp P.ULT j blockWidth
          condBr continue pixelLoopX exitPixelLoopX

        exitPixelLoopX <- block `named` "end j loop"
        do -- i += 1
          tmp1 <- load iPtr 0
          tmp2 <- add tmp1 (C.int32 1)
          store iPtr 0 tmp2
          i <- load iPtr 0
          continue <- icmp P.ULT i blockHeight
          condBr continue pixelLoopY exitPixelLoopY

        exitPixelLoopY <- block `named` "end i loop"
        -- The issues byte: bit 0 for an arena overflow, bit 1 for a list
        -- indexed out of range, as for tool handlers.
        ovf8 <- load anyOverflow 0 >>= (`zext` AST.i8)
        bad8 <- load anyIndexError 0 >>= (`zext` AST.i8) >>= (`shl` C.int8 1)
        LLVM.IRBuilder.Instruction.or ovf8 bad8 >>= store issuesOutArg 0
        retVoid


-- | C function pointers (one per draw primitive) that a compiled tool's
-- 'DrawCommand's call back into Haskell.  Each field is an LLVM operand of the
-- appropriate function-pointer type.  Viewers don't draw, so they pass
-- 'Nothing' to 'compileCode'; tool handlers pass 'Just'.
data DrawVTable = DrawVTable
  { dvClear  :: Operand   -- ^ void()
  , dvStroke :: Operand   -- ^ void(i8 r, i8 g, i8 b)
  , dvFill   :: Operand   -- ^ void(i8 r, i8 g, i8 b)
  -- (each point is homogeneous, [a : b] (see 'Language.Draw.DrawSink'), as
  -- four doubles: re a, im a, re b, im b)
  , dvPoint  :: Operand   -- ^ void(point)
  , dvLine   :: Operand   -- ^ void(point, point)
  , dvCircle :: Operand   -- ^ void(i8 flags, double r, point): bit 0 filled, bit 1 radius in pixels
  , dvRect   :: Operand   -- ^ void(i8 fill, point, point)
  , dvWrite  :: Operand   -- ^ void(i8* text, point)
  }

-- | Compile a single tool event handler into a native function.  Unlike a
-- viewer kernel there is no pixel loop: the body runs once.  ABI (in order):
-- eight draw-callback function pointers and the host's number formatter (all
-- passed as i8*; see 'ArenaState' for the formatter), the arena pointer and
-- size, a 1-byte status-out pointer, then the handler's environment values
-- (see 'toolInOut').  Draw commands in the body 'call' the vtable; list
-- allocations use the arena.  The status byte gets bit 0 set if the arena
-- overflowed, and bit 1 if a list was indexed out of range.
compileToolHandler :: forall e
                    . EnvironmentProxy e
                   -> AST.Name
                   -> Code e
                   -> Either String AST.Module
compileToolHandler envp name code = runExcept $
  buildModuleT "compiled tool handler" $ do
    let drawParams =
          [ (AST.ptr AST.i8, ParameterName "draw.clear")
          , (AST.ptr AST.i8, ParameterName "draw.stroke")
          , (AST.ptr AST.i8, ParameterName "draw.fill")
          , (AST.ptr AST.i8, ParameterName "draw.point")
          , (AST.ptr AST.i8, ParameterName "draw.line")
          , (AST.ptr AST.i8, ParameterName "draw.circle")
          , (AST.ptr AST.i8, ParameterName "draw.rect")
          , (AST.ptr AST.i8, ParameterName "draw.write")
          , (AST.ptr AST.i8, ParameterName "text.format")
          , (AST.ptr AST.i8, ParameterName "autocolor")
          , (AST.ptr AST.i8, ParameterName "autocolor.dir")
          , (AST.ptr AST.i8, ParameterName "table.new")
          , (AST.ptr AST.i8, ParameterName "table.thaw")
          , (AST.ptr AST.i8, ParameterName "table.resize")
          , (AST.ptr AST.i8, ParameterName "table.copy") ]
        arenaParams    = [ (AST.ptr AST.i8, ParameterName "#arenaPtr")
                         , (AST.i32,        ParameterName "#arenaSize") ]
        overflowParams = [ (AST.ptr AST.i8, ParameterName "#overflowOut")
                         , (AST.ptr AST.i8, ParameterName "#cancel") ]
        params = drawParams ++ arenaParams ++ overflowParams ++ toToolParameterList envp
        fnPtrTy rTy aTys = AST.ptr (AST.FunctionType rTy aTys False)
    function name params AST.void $ \allArgs -> do
      getExtern <- getGetExtern
      _entry <- block `named` "tool_entry"
      let (drawArgs, afterDraw) = splitAt 15 allArgs
          (arenaPtrArg : arenaSizeArg : overflowArg : cancelArg : rawEnvArgs) = afterDraw
          [clearP, strokeP, fillP, pointP, lineP, circleP, rectP, writeP, formatP, autocolorP, autocolorDirP, tableNewP, tableThawP, tableResizeP, tableCopyP] = drawArgs

      bumpAlloca <- alloca (AST.ptr AST.i8) Nothing 0
      store bumpAlloca 0 arenaPtrArg
      arenaEnd <- gep arenaPtrArg [arenaSizeArg]
      overflowFlag <- alloca AST.i1 Nothing 0
      store overflowFlag 0 (C.bit 0)
      indexError <- alloca AST.i1 Nothing 0
      store indexError 0 (C.bit 0)
      formatF <- bitcast formatP
                   (fnPtrTy AST.i32 [AST.i8, AST.double, AST.double, AST.ptr AST.i8, AST.i32])
      emptyText <- emptyTextGlobal
      autocolorF <- bitcast autocolorP autocolorFnType
      tableNewF <- bitcast tableNewP tableNewFnType
      tableThawF <- bitcast tableThawP tableThawFnType
      tableResizeF <- bitcast tableResizeP tableResizeFnType
      tableCopyF <- bitcast tableCopyP tableCopyFnType
      let arenaState = ArenaState bumpAlloca arenaEnd overflowFlag indexError emptyText (Just formatF)
                                  (Just (autocolorF, autocolorDirP)) (Just (tableNewF, tableThawF, tableResizeF, tableCopyF))
                                  (Just (cancelArg, overflowArg))

      clearF  <- bitcast clearP  (fnPtrTy AST.void [])
      strokeF <- bitcast strokeP (fnPtrTy AST.void [AST.i8, AST.i8, AST.i8])
      fillF   <- bitcast fillP   (fnPtrTy AST.void [AST.i8, AST.i8, AST.i8])
      let pt = replicate 4 AST.double
      pointF  <- bitcast pointP  (fnPtrTy AST.void pt)
      lineF   <- bitcast lineP   (fnPtrTy AST.void (pt ++ pt))
      circleF <- bitcast circleP (fnPtrTy AST.void ([AST.i8, AST.double] ++ pt))
      rectF   <- bitcast rectP   (fnPtrTy AST.void ([AST.i8] ++ pt ++ pt))
      writeF  <- bitcast writeP  (fnPtrTy AST.void (AST.ptr AST.i8 : pt))
      let vt = DrawVTable { dvClear = clearF, dvStroke = strokeF, dvFill = fillF
                          , dvPoint = pointF, dvLine = lineF, dvCircle = circleF
                          , dvRect = rectF, dvWrite = writeF }

      args <- allocaToolArgs envp rawEnvArgs
      runReaderT (compileCode getExtern arenaState (Just vt) code) args

      -- The status byte: bit 0 for an arena overflow, bit 1 for a list
      -- indexed out of range. (Bit 2 means the run stopped early, when it
      -- was asked to: see 'checkCancelled'.)
      ovf8 <- load overflowFlag 0 >>= (`zext` AST.i8)
      idx8 <- load indexError 0 >>= (`zext` AST.i8) >>= (`shl` C.int8 1)
      status <- LLVM.IRBuilder.Instruction.or ovf8 idx8
      store overflowArg 0 status
      retVoid

-- | In a tool handler, stop at once if its run has been asked to stop
-- (see 'asCancel'): set the status byte's bit 2, and return. The flag is
-- read with a volatile load, since another thread sets it, so that it
-- isn't hoisted out of the loop that checks it.
checkCancelled :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m) => ArenaState -> m ()
checkCancelled arena = forM_ (asCancel arena) $ \(flagPtr, statusPtr) -> mdo
  flag <- emitInstr AST.i8 (AST.Load True flagPtr Nothing 1 [])
  stop <- icmp P.NE flag (C.int8 0)
  condBr stop stopB goB
  stopB <- block `named` "tool_cancelled"
  store statusPtr 0 (C.int8 4)
  retVoid
  goB <- block `named` "tool_continue"
  pure ()

-- | The type of the host's autocolor lookup (see 'asAutocolor').
autocolorFnType :: AST.Type
autocolorFnType = AST.ptr (AST.FunctionType AST.i32
  [AST.ptr AST.i8, AST.i8, AST.i32, AST.double, AST.double] False)

compileCode :: forall m env
             . (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
            => (String -> Operand)
            -> ArenaState
            -> Maybe DrawVTable
            -> Code env
            -> ReaderT (Context OperandPtr env) m ()
compileCode getExtern arena mvtable = indexedFold @(OperandPtrContext m) $ \case

  Block body -> sequence_ body

  NoOp -> pure ()

  TableAllocate pf _ d ty sizes p q mfill -> withKnownType ty $ withKnownNat d $ do
    (newF, _, _, _) <- maybe (throwError "Only a tool can reset a table.") pure (asTables arena)
    sizes' <- mapM (fmap getIntegerOp . value_ getExtern arena) sizes
    (x1, y1) <- getComplexOp <$> value_ getExtern arena p
    (x2, y2) <- getComplexOp <$> value_ getExtern arena q
    ctx <- ask
    fill <- traverse (value_ getExtern arena) mfill
    let slot = getTableSlot (getBinding ctx pf)
    buildTableAllocate arena newF ty slot sizes' (x1, y1) (x2, y2) fill

  TableWrite pf _ d ty cell v -> withKnownType ty $ withKnownNat d $ do
    (_, thawF, _, _) <- maybe (throwError "Only a tool can write to a table.") pure (asTables arena)
    v' <- value_ getExtern arena v
    cell' <- case cell of
      CellAt ixs -> Left <$> mapM (fmap getIntegerOp . value_ getExtern arena) ixs
      CellNear z rest -> do
        z' <- getComplexOp <$> value_ getExtern arena z
        rest' <- mapM (fmap getIntegerOp . value_ getExtern arena) rest
        pure (Right (z', rest'))
    ctx <- ask
    let slot = getTableSlot (getBinding ctx pf)
    buildTableWrite getExtern arena thawF ty slot cell' v'

  TableWriteSlice pf _ d ty sl xs -> withKnownType ty $ withKnownNat d $ do
    (_, thawF, _, _) <- maybe (throwError "Only a tool can write to a table.") pure (asTables arena)
    listHead <- getListOp <$> value_ getExtern arena xs
    ctx <- ask
    let slot = getTableSlot (getBinding ctx pf)
    -- (the point's cell is found in the table as it is before it's thawed,
    -- which is in the same place)
    desc <- lift (load slot 0)
    ixs <- sliceIndicesOp getExtern arena desc sl
    lift (buildTableWriteSlice arena thawF ty slot ixs listHead)

  TableCopySlice pf _ d ty sl m src srcSl -> withKnownType ty $ withKnownNat d $ withKnownNat m $ do
    (_, thawF, _, copyF) <- maybe (throwError "Only a tool can write to a table.") pure (asTables arena)
    srcDesc <- getTableOp <$> value_ getExtern arena src
    srcIxs <- sliceIndicesOp getExtern arena srcDesc srcSl
    ctx <- ask
    let slot = getTableSlot (getBinding ctx pf)
    desc <- lift (load slot 0)
    ixs <- sliceIndicesOp getExtern arena desc sl
    lift (buildTableCopySlice arena thawF copyF ty slot ixs srcDesc srcIxs)

  TableResize pf _ d ty sizes mfill -> withKnownType ty $ withKnownNat d $ do
    (_, _, resizeF, _) <- maybe (throwError "Only a tool can resize a table.") pure (asTables arena)
    sizes' <- mapM (fmap getIntegerOp . value_ getExtern arena) sizes
    fill <- traverse (value_ getExtern arena) mfill
    ctx <- ask
    let slot = getTableSlot (getBinding ctx pf)
    lift (buildTableResize arena resizeF ty slot sizes' fill)

  Set pf _ e -> do
    x <- value_ getExtern arena e
    ctx <- ask
    storeOperand x (withKnownType (typeOfValue e) (getBinding ctx pf))
    freezeIfTable x
    pure ()

  Let pf name val body -> do
    x <- value_ getExtern arena val
    let t = typeOfValue val
    ptr <- allocaOp t
    storeOperand x ptr
    freezeIfTable x
    recallIsAbsent (absentInTail pf) $ do
      ctx <- Bind name t ptr <$> ask
      lift (runReaderT body ctx)

  IfThenElse cond yes no -> mdo
    c <- value_ getExtern arena cond >>= detypeOperand BooleanType
    condBr c yesLabel noLabel

    yesLabel <- block
    void yes
    br nextLabel

    noLabel <- block
    void no
    br nextLabel

    nextLabel <- block
    pure ()


  -- `Let` does not hoist `allocaOp` outside of loops, so a loop allocates
  -- fresh stack space for a variable on every new iteration. We avoided stack
  -- overflows so far, because the -O2 optimizations removed allocations in
  -- simple enough scripts.

  DoWhile cond body -> mdo
    stackPtr <- call (getExtern "stacksave") []
    br loop

    loop <- block
    lift (checkCancelled arena)
    void body
    _ <- call (getExtern "stackrestore") [(stackPtr, [])]
    test <- value_ getExtern arena cond >>= detypeOperand BooleanType
    condBr test loop exit

    exit <- block
    pure ()

  -- | Iterate over each element of a list variable.
  ForEach pfList _listName (ListType itemTy) itemName pfNoItem _env _ body ->
    recallIsAbsent pfNoItem $ do
    ctx <- ask
    -- The list as it is when the loop starts (lists never change in place,
    -- so assigning the variable in the body doesn't affect the loop).
    listPtr <- lift $ getListOp <$> derefOperand (getBinding ctx pfList)
    len <- lift $ listLength listPtr
    kAlloca <- lift $ alloca AST.i32 Nothing 0
    lift $ store kAlloca 0 (C.int32 0)
    -- Allocate a stack slot for the current element.
    elemSlot <- lift $ allocaOp itemTy
    -- As in `DoWhile`: give back the stack the body allocates (its `Let`s)
    -- after each pass, or a long loop overflows the stack.
    stackPtr <- lift $ call (getExtern "stacksave") []
    mdo
      lift $ br loopHead

      loopHead <- block `named` "foreach_head"
      k <- lift $ load kAlloca 0
      more <- lift $ icmp P.SLT k len
      lift $ condBr more loopBody loopExit

      loopBody <- block `named` "foreach_body"
      lift (checkCancelled arena)
      elem_ <- lift $ listSlot itemTy listPtr k >>= loadListElem itemTy
      lift $ storeOperand elem_ elemSlot
      -- Run the body with the element bound in the context.
      lift $ runReaderT body (Bind itemName itemTy elemSlot ctx)
      _ <- lift $ call (getExtern "stackrestore") [(stackPtr, [])]
      lift $ add k (C.int32 1) >>= store kAlloca 0
      lift $ br loopHead

      loopExit <- block `named` "foreach_exit"
      pure ()

  -- | Find the first list element matching a predicate; run action or fallback.
  Lookup pfList _listName (ListType itemTy) itemName pfNoItem _extEnv _env
         predicate action fallback ->
    recallIsAbsent pfNoItem $ do
    ctx <- ask
    listPtr <- lift $ getListOp <$> derefOperand (getBinding ctx pfList)
    len <- lift $ listLength listPtr
    kAlloca <- lift $ alloca AST.i32 Nothing 0
    lift $ store kAlloca 0 (C.int32 0)
    elemSlot <- lift $ allocaOp itemTy
    stackPtr <- lift $ call (getExtern "stacksave") []
    mdo
      lift $ br loopHead

      loopHead <- block `named` "lookup_head"
      k <- lift $ load kAlloca 0
      more <- lift $ icmp P.SLT k len
      lift $ condBr more loopBody notFound

      loopBody <- block `named` "lookup_body"
      lift (checkCancelled arena)
      elem_ <- lift $ listSlot itemTy listPtr k >>= loadListElem itemTy
      lift $ storeOperand elem_ elemSlot
      -- Evaluate the predicate in the extended context.
      let extCtx = Bind itemName itemTy elemSlot ctx
      testBit <- lift $ runReaderT (value_ getExtern arena predicate) extCtx
                   >>= detypeOperand BooleanType
      lift $ condBr testBit foundBlock nextIter

      nextIter <- block `named` "lookup_next"
      _ <- lift $ call (getExtern "stackrestore") [(stackPtr, [])]
      lift $ add k (C.int32 1) >>= store kAlloca 0
      lift $ br loopHead

      foundBlock <- block `named` "lookup_found"
      lift $ runReaderT action extCtx
      lift $ br exit

      notFound <- block `named` "lookup_not_found"
      lift $ case fallback of
        Nothing  -> pure ()
        Just alt -> runReaderT alt ctx
      lift $ br exit

      exit <- block `named` "lookup_exit"
      pure ()

  DrawCommand d -> case mvtable of
    Nothing -> throwError "internal error: draw command compiled without a draw vtable"
    Just vt -> do
      -- A point Value is homogeneous, a tuple of two complex numbers,
      -- passed as its four parts.
      let withPt pv k = value_ getExtern arena pv >>= \case
            TupleOp (OCons (ComplexOp aRe aIm) (OCons (ComplexOp bRe bIm) ONil)) -> k [(aRe,[]),(aIm,[]),(bRe,[]),(bIm,[])]
      case d of
        Clear _ -> void $ call (dvClear vt) []
        SetStroke _ cv -> value_ getExtern arena cv >>= \case
          ColorOp r g b -> void $ call (dvStroke vt) [(r,[]),(g,[]),(b,[])]
        SetFill _ cv -> value_ getExtern arena cv >>= \case
          ColorOp r g b -> void $ call (dvFill vt) [(r,[]),(g,[]),(b,[])]
        DrawPoint _ pv -> withPt pv $ \p ->
          void $ call (dvPoint vt) p
        DrawLine _ p1 p2 -> withPt p1 $ \p -> withPt p2 $ \q ->
          void $ call (dvLine vt) (p ++ q)
        DrawCircle _ fill unit rv pv -> value_ getExtern arena rv >>= \case
          RealOp r -> withPt pv $ \p ->
            void $ call (dvCircle vt)
              ([(C.int8 ((if fill then 1 else 0) + (if unit == ScreenPixels then 2 else 0)),[]),(r,[])] ++ p)
        DrawRect _ fill p1 p2 -> withPt p1 $ \p -> withPt p2 $ \q ->
          void $ call (dvRect vt) ((C.int8 (if fill then 1 else 0),[]) : p ++ q)
        Write _ tv pv -> value_ getExtern arena tv >>= \case
          TextOp txt -> withPt pv $ \p ->
            void $ call (dvWrite vt) ((txt,[]) : p)


-- | A module-local constant empty string, the value of any text that didn't
-- fit in the arena. (Private, since every tool handler is a separate module
-- in the same JIT session.)
emptyTextGlobal :: MonadModuleBuilder m => m Operand
emptyTextGlobal = do
  let nm = "fs.empty_text"
      ty = AST.ArrayType 1 AST.i8
  emitDefn $ AST.GlobalDefinition G.GlobalVariable
    { G.name            = nm
    , G.linkage         = L.Private
    , G.visibility      = V.Default
    , G.dllStorageClass = Nothing
    , G.threadLocalMode = Nothing
    , G.unnamedAddr     = Nothing
    , G.isConstant      = True
    , G.type'           = ty
    , G.addrSpace       = AS.AddrSpace 0
    , G.initializer     = Just (AC.Array AST.i8 [AC.Int 8 0])
    , G.section         = Nothing
    , G.comdat          = Nothing
    , G.alignment       = 0
    , G.metadata        = []
    }
  pure $ AST.ConstantOperand $
    AC.GetElementPtr True (AC.GlobalReference (AST.ptr ty) nm) [AC.Int 32 0, AC.Int 32 0]

data OperandPtrContext :: (* -> *) -> Environment -> Exp *
type instance Eval (OperandPtrContext m env) =
  ReaderT (Context OperandPtr env) m ()

allocaArgs :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
               => EnvironmentProxy env
               -> [Operand]
               -> m (Context OperandPtr env)
allocaArgs EmptyEnvProxy [] = pure EmptyContext
allocaArgs (BindingProxy name ty env) (op:ops) =
  Bind name ty <$> allocaArg ty op
               <*> allocaArgs env ops
allocaArgs _ _ =
  throwError "internal error: mismatched environment/args counts"

allocaArg :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
         => TypeProxy t
         -> Operand
         -> m (PtrOp t)
allocaArg t op = do
  ptr <- allocaOp t
  x <- typedOperand t op
  storeOperand x ptr
  pure ptr

-- | Scalar tool-handler arguments are passed in/out: the caller hands the
-- kernel a pointer to a cell, so a 'Set' of a config variable is visible to the
-- host after the call (write-back; e.g. the Select tool sets a coordinate,
-- the movable-roots Newton's method project's \"Move roots\" tool sets
-- @drag_target@, or spider builds up its
-- @kneading_seq@ text, and its @spider@ list of legs).  This predicate must agree between
-- 'toToolParameterList' (param types), 'bindToolArg', and the host's marshaller.
toolInOut :: TypeProxy t -> Bool
toolInOut = \case
  IntegerType -> True
  RealType    -> True
  BooleanType -> True
  ComplexType -> True
  ColorType   -> True
  TextType    -> True
  ListType _  -> True
  TableType{} -> True
  -- (a tuple whose parts are each passed as pointers, which compiled
  -- code writes through: see 'Backend.LLVM.Operand.typedOperandPtr')
  TupleType ts -> Prelude.and (typeProxiesList byPointer ts)
  _           -> False
  where
    byPointer :: TypeProxy u -> Bool
    byPointer = \case
      ComplexType -> True
      ColorType -> True
      TupleType ts -> Prelude.and (typeProxiesList byPointer ts)
      _ -> False

-- | A table that another variable now holds too is shared: writing either
-- one copies it first (see "Backend.LLVM.Table").
freezeIfTable :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m) => Op t -> m ()
freezeIfTable = \case
  TableOp desc -> freezeDescriptor desc
  _ -> pure ()

-- | Parameter types for a tool handler's environment: in/out types become
-- pointers; everything else keeps its by-value representation.
toToolParameterList :: EnvironmentProxy env -> [(AST.Type, ParameterName)]
toToolParameterList = \case
  EmptyEnvProxy -> []
  BindingProxy name t env ->
    let ty = if toolInOut t then toLLVMPtrType t else toLLVMType t
    in (ty, ParameterName (fromString (symbolVal name))) : toToolParameterList env

allocaToolArgs :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
               => EnvironmentProxy env
               -> [Operand]
               -> m (Context OperandPtr env)
allocaToolArgs EmptyEnvProxy [] = pure EmptyContext
allocaToolArgs (BindingProxy name ty env) (op:ops) =
  Bind name ty <$> bindToolArg ty op <*> allocaToolArgs env ops
allocaToolArgs _ _ =
  throwError "internal error: mismatched environment/args counts (tool)"

-- | Bind a tool handler's environment argument.  In/out types receive a pointer
-- and are bound directly to the caller's cell (so 'Set' writes are visible to
-- the host); other types are bound by value as usual.
bindToolArg :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
            => TypeProxy t -> Operand -> m (PtrOp t)
bindToolArg ty op
  | toolInOut ty = typedOperandPtr ty op
  | otherwise    = allocaArg ty op

-- | A slice's indices in a table (a descriptor), one per dimension: a
-- point gives the first two.
sliceIndicesOp :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
               => (String -> Operand) -> ArenaState -> Operand -> TableSliceAt env
               -> ReaderT (Context OperandPtr env) m [Maybe Operand]
sliceIndicesOp getExtern arena desc (SliceAt mz ixs) = do
  pointed <- forM mz $ \z -> do
    (x, y) <- getComplexOp <$> value_ getExtern arena z
    map Just <$> lift (pointIndices getExtern desc x y)
  rest <- mapM (traverse (fmap getIntegerOp . value_ getExtern arena)) ixs
  pure (fromMaybe [] pointed ++ rest)
