{-# language OverloadedStrings, RecursiveDo #-}
module Backend.LLVM.Value
  ( value_
  , buildValue
  , getGetExtern
  ) where

import FractalStream.Prelude

import Backend.LLVM.Operand
import Backend.LLVM.Table

import Language.Value
import Data.Indexed.Functor
import Data.Color

import LLVM.IRBuilder.Module
import LLVM.IRBuilder.Monad
import LLVM.IRBuilder.Instruction
import qualified LLVM.IRBuilder.Constant as C
import qualified LLVM.AST.IntegerPredicate as P
import qualified LLVM.AST.IntegerPredicate as IP
import qualified LLVM.AST.FloatingPointPredicate as P
import qualified LLVM.IRBuilder.Instruction as I
import qualified LLVM.AST.Type as AST
import qualified LLVM.AST.Constant as AC
import LLVM.AST.Operand (Operand(ConstantOperand))
import LLVM.AST.Name (Name)
import qualified LLVM.AST as AST
import qualified LLVM.AST.Global as G
import qualified LLVM.AST.FunctionAttribute as FA
import qualified LLVM.AST.Linkage as L
import qualified LLVM.AST.Visibility as V
import qualified LLVM.AST.AddrSpace as AS
import LLVM.IRBuilder.Internal.SnocList (getSnocList)

import Control.Monad.Fix
import qualified Data.Map as Map

value_ :: forall env t m
       . (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
      => (String -> Operand)
      -> ArenaState
      -> Value '(env, t)
      -> ReaderT (Context OperandPtr env) m (Op t)
value_ = buildValue

data CtxOp :: (* -> *) -> (Environment, FSType) -> Exp *
type instance Eval (CtxOp m et) =
  ReaderT (Context OperandPtr (Env et)) m (Op (Ty et))

buildValue :: forall env t' m
            . (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
           => (String -> Operand)
           -> ArenaState
           -> Value '(env, t')
           -> ReaderT (Context OperandPtr env) m (Op t')
buildValue getExtern arena = indexedFold go'
  where
    go' :: forall et. ValueF (CtxOp m) et -> Eval (CtxOp m et)
    go' x = case toIndex x of { EnvType _ -> go x }

    go :: forall env' t. (KnownEnvironment env') => ValueF (CtxOp m) '(env', t) -> Eval (CtxOp m '(env', t))
    go = \case
      Var _ t pf -> withKnownType t $ do
        ctx <- ask
        derefOperand (getBinding ctx pf)

      LocalLet name vt pf v _ e -> recallIsAbsent pf $ do
        vptr <- allocaOp vt
        vv <- v
        storeOperand vv vptr
        withReaderT (Bind name vt vptr) e

      Const (Scalar BooleanType b) -> pure (BooleanOp (C.bit (if b then 1 else 0)))
      Const (Scalar IntegerType n) -> pure (IntegerOp (C.int32 (fromIntegral n)))
      Const (Scalar RealType x) -> pure (RealOp (C.double x))
      Const (Scalar ComplexType (x :+ y)) ->
        pure (ComplexOp (C.double x) (C.double y))
      Const (Scalar ColorType c) ->
        let (r,g,b) = colorToRGB c
        in pure (ColorOp (C.int8 (fromIntegral r))
                         (C.int8 (fromIntegral g))
                         (C.int8 (fromIntegral b)))

      Const (Scalar (TupleType ts) xs) ->
        let consts :: forall us. TypeProxies us -> HTuple us -> ReaderT (Context OperandPtr env') m (OpParts us)
            consts TNil HNil = pure ONil
            consts (TCons t1 rest) (HCons x xs') = OCons <$> go @env' (Const (Scalar t1 x)) <*> consts rest xs'
        in TupleOp <$> consts ts xs

      Const (Scalar TextType str) -> lift (textLiteral arena str)

      Const (Scalar t _) ->
        throwError ("The LLVM backend can not compile constants of type " ++ showType t)

      -- ------------------------------------------------------------------ --
      -- List literal: one block in the arena (see 'buildLitList').
      -- ------------------------------------------------------------------ --
      List ty mElems -> do
        elems <- sequence mElems   -- evaluate all elements first
        case elems of
          [] -> pure (ListOp nullI8Ptr)
          _  -> lift $ buildLitList arena ty elems

      -- ------------------------------------------------------------------ --
      -- Join: the lists one after the other, copied into one new list.
      -- ------------------------------------------------------------------ --
      Join ty mLists -> do
        lists <- sequence mLists
        lift $ buildJoin getExtern arena ty (map getListOp lists)

      -- ------------------------------------------------------------------ --
      -- Remove: filter by predicate; keep elements where pred is FALSE.
      -- ------------------------------------------------------------------ --
      Remove name ty pf mxs mtest -> recallIsAbsent pf $ do
        ctx <- ask
        xs <- mxs
        let headPtr = getListOp xs
        elemSlot <- allocaOp ty
        lift $ buildFilter arena ty headPtr elemSlot $ \slot -> do
          testOp <- runReaderT mtest (Bind name ty slot ctx)
          detypeOperand BooleanType testOp

      -- ------------------------------------------------------------------ --
      -- Transform: apply a function to every element, producing a new list.
      -- ------------------------------------------------------------------ --
      Transform name ty1 _ty2 pf mxs mf -> recallIsAbsent pf $ do
        ctx <- ask
        xs <- mxs
        let headPtr = getListOp xs
            ty2 = _ty2
        elemSlot <- allocaOp ty1
        lift $ buildMap arena ty1 ty2 headPtr elemSlot $ \slot ->
          runReaderT mf (Bind name ty1 slot ctx)

      -- ------------------------------------------------------------------ --
      -- Find: return the first element matching pred, or the default.
      -- ------------------------------------------------------------------ --
      Find name ty pf mxs mtest mdefault -> recallIsAbsent pf $ do
        ctx <- ask
        xs    <- mxs
        defOp <- mdefault
        let headPtr = getListOp xs
        elemSlot <- allocaOp ty
        lift $ buildFind arena ty headPtr elemSlot defOp $ \slot -> do
          testOp <- runReaderT mtest (Bind name ty slot ctx)
          detypeOperand BooleanType testOp

      -- ------------------------------------------------------------------ --
      -- Length: the list's header.
      -- ------------------------------------------------------------------ --
      Length _ mxs -> do
        xs <- mxs
        lift $ buildLength (getListOp xs)

      -- ------------------------------------------------------------------ --
      -- Index: 1-based indexing, optionally cyclic.
      -- ------------------------------------------------------------------ --
      Index ty cyclic mxs mi -> do
        xs <- mxs
        i  <- mi
        let headPtr = getListOp xs
            iOp = case i of IntegerOp v -> v
        lift $ buildIndex arena ty cyclic headPtr iOp

      -- (step 4 of TABLES_PLAN.md)
      TableIndex _ ty mtbl mixs -> do
        desc <- getTableOp <$> mtbl
        ixs <- mapM (fmap getIntegerOp) mixs
        lift $ buildTableRead arena ty desc ixs

      TablePoint _ ty mtbl mz mixs -> do
        desc <- getTableOp <$> mtbl
        (x, y) <- getComplexOp <$> mz
        rest <- mapM (fmap getIntegerOp) mixs
        lift $ buildTablePoint getExtern arena ty desc x y rest

      TableSlice _ ty mtbl mmz mixs -> do
        desc <- getTableOp <$> mtbl
        mz <- traverse (fmap getComplexOp) mmz
        rest <- mapM (traverse (fmap getIntegerOp)) mixs
        lift $ do
          pointed <- forM mz $ \(x, y) -> map Just <$> pointIndices getExtern desc x y
          buildTableSliceRead arena ty desc (fromMaybe [] pointed ++ rest)

      TableSize _ _ sz mtbl -> do
        desc <- getTableOp <$> mtbl
        lift $ buildTableSize sz desc

      TableContains _ ty mtbl mz -> do
        desc <- getTableOp <$> mtbl
        (x, y) <- getComplexOp <$> mz
        lift $ buildTableContains getExtern ty desc x y

      TableCell _ _ sz mtbl mz -> do
        desc <- getTableOp <$> mtbl
        (x, y) <- getComplexOp <$> mz
        lift $ buildTableCell getExtern sz desc x y

      TableCellPoint _ _ mtbl mj mk -> do
        desc <- getTableOp <$> mtbl
        j <- getIntegerOp <$> mj
        k <- getIntegerOp <$> mk
        lift $ buildTableCellPoint desc j k

      -- ------------------------------------------------------------------ --
      -- Range: integer range [lo..hi].
      -- ------------------------------------------------------------------ --
      Range mlo mhi -> do
        lo <- mlo
        hi <- mhi
        let loOp = case lo of IntegerOp v -> v
            hiOp = case hi of IntegerOp v -> v
        lift $ buildRange arena loOp hiOp

      ConcatText mparts -> do
        parts <- sequence mparts
        lift (concatText getExtern arena [ p | TextOp p <- parts ])

      And x y -> ((,) <$> x <*> y) >>= \case
        (BooleanOp lhs, BooleanOp rhs) -> BooleanOp <$> I.and lhs rhs
      Or x y -> ((,) <$> x <*> y) >>= \case
        (BooleanOp lhs, BooleanOp rhs) -> BooleanOp <$> I.or  lhs rhs
      Not b -> b >>= \case { BooleanOp x -> BooleanOp <$> I.xor x (C.bit 1) }

      R2C r -> r <&> \case { RealOp    x -> ComplexOp x (C.double 0.0) }
      I2R i -> i >>= \case { IntegerOp x -> RealOp <$> sitofp x AST.double }
      C2R2 z -> z <&> \case { ComplexOp x y -> TupleOp (OCons (RealOp x) (OCons (RealOp y) ONil)) }
      ToText ty mx -> case asTextFormat arena of
        Nothing -> throwError "Text can only be computed in tool scripts"
        Just fmt -> do
          x <- mx
          (tag, re', im') <- case (ty, x) of
            (IntegerType, IntegerOp v) -> (\d -> (0, d, C.double 0)) <$> sitofp v AST.double
            (RealType, RealOp v)       -> pure (1, v, C.double 0)
            (ComplexType, ComplexOp a b) -> pure (2, a, b)
            _ -> throwError ("The LLVM backend can not convert " ++ showType ty ++ " to text")
          lift (formatNumber arena fmt tag re' im')

      ReC z -> z <&> \case { ComplexOp x _ -> RealOp x }
      ImC z -> z <&> \case { ComplexOp _ y -> RealOp y }

      TupleV _ ps ->
        let parts :: forall us. Parts (CtxOp m) env' us -> ReaderT (Context OperandPtr env') m (OpParts us)
            parts PNil = pure ONil
            parts (PCons x rest) = OCons <$> x <*> parts rest
        in TupleOp <$> parts ps
      ProjV _ e p -> p <&> \case { TupleOp ps -> opPart e ps }

      Autocolor mode n mp -> case asAutocolor arena of
        Nothing -> throwError "`autocolor` can't be used here"
        Just (f, dir) -> mp >>= \case
          ComplexOp x y -> do
            rgb <- call f [ (dir, []), (C.int8 (autocolorModeCode mode), [])
                          , (C.int32 (fromIntegral n), []), (x, []), (y, []) ]
            let byte k = lshr rgb (C.int32 k) >>= (`trunc` AST.i8)
            ColorOp <$> byte 16 <*> byte 8 <*> byte 0

      RGB mr mg mb -> ((,,) <$> mr <*> mg <*> mb) >>= \case
        (RealOp r, RealOp g, RealOp b) -> do
          -- Round to the nearest byte, matching the pure interpreter's
          -- 'round' (Language.Value.Evaluator) -- 'fptoui' alone
          -- truncates toward zero instead, which previously made the
          -- LLVM and pure backends render RGB literals differently.
          -- Each component is clamped to [0, 1] first (NaN counts as 0,
          -- as 'Language.Value.Evaluator.clamp01' has it): converting a
          -- double outside [0, 256) to a byte is undefined, and made
          -- `rgb(300/255, 0, 0)` come out dark.
          let byte c = do
                pos <- fcmp P.OGT c (C.double 0)
                c0 <- select pos c (C.double 0)
                below1 <- fcmp P.OLT c0 (C.double 1)
                c1 <- select below1 c0 (C.double 1)
                scaled <- fmul c1 (C.double 255.0) >>= (`fadd` C.double 0.5)
                fptoui scaled AST.i8
          ColorOp <$> byte r <*> byte g <*> byte b

      InvertRGB c -> c >>= \case
        ColorOp r g b -> ColorOp <$> sub (C.int8 255) r
                                 <*> sub (C.int8 255) g
                                 <*> sub (C.int8 255) b

      Blend ms mc mc' -> ((,,) <$> ms <*> mc <*> mc') >>= \case
        (RealOp s, ColorOp r g b, ColorOp r' g' b') -> do
          rf  <- uitofp r  AST.double
          gf  <- uitofp g  AST.double
          bf  <- uitofp b  AST.double
          rf' <- uitofp r' AST.double
          gf' <- uitofp g' AST.double
          bf' <- uitofp b' AST.double
          rr <- fmul s rf
          gg <- fmul s gf
          bb <- fmul s bf
          s' <- fsub (C.double 1.0) s
          rr' <- fmul s' rf'
          gg' <- fmul s' gf'
          bb' <- fmul s' bf'
          cr <- fadd rr rr'
          cg <- fadd gg gg'
          cb <- fadd bb bb'
          ColorOp <$> fptoui cr AST.i8 <*> fptoui cg AST.i8 <*> fptoui cb AST.i8

      -- Only the branch taken is evaluated: some values have side effects
      -- (`autocolor` adds to a table), so both can't be computed and one
      -- picked with `select`. (LLVM turns a branch between cheap, pure
      -- values back into a `select` anyway.)
      ITE t mc myes mno -> mc >>= \case
        BooleanOp cond -> do
          yesBlock <- freshName "ite.yes"
          noBlock <- freshName "ite.no"
          mergeBlock <- freshName "ite.merge"
          condBr cond yesBlock noBlock
          emitBlockStart yesBlock
          yes <- myes
          yesEnd <- currentBlock
          br mergeBlock
          emitBlockStart noBlock
          no <- mno
          noEnd <- currentBlock
          br mergeBlock
          emitBlockStart mergeBlock
          lift (mergeBranches t (yes, yesEnd) (no, noEnd))

      Eql BooleanType x y -> ((,) <$> x <*> y) >>= \case
        (BooleanOp lhs, BooleanOp rhs) ->
          BooleanOp <$> icmp P.EQ lhs rhs

      Eql IntegerType x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) ->
           BooleanOp <$> icmp P.EQ lhs rhs

      Eql RealType x y -> ((,) <$> x <*> y) >>= \case
         (RealOp lhs, RealOp rhs) ->
           BooleanOp <$> fcmp P.OEQ lhs rhs

      Eql ComplexType x y -> ((,) <$> x <*> y) >>= \case
         (ComplexOp lhsX lhsY, ComplexOp rhsX rhsY) -> do
           cX <- fcmp P.OEQ lhsX rhsX
           cY <- fcmp P.OEQ lhsY rhsY
           BooleanOp <$> I.and cX cY

      Eql (TupleType ts) x y -> ((,) <$> x <*> y) >>= \case
          (TupleOp xs, TupleOp ys) ->
            let eqs :: forall us. TypeProxies us -> OpParts us -> OpParts us -> ReaderT (Context OperandPtr env') m Operand
                eqs TNil ONil ONil = pure (C.bit 1)
                eqs (TCons t1 rest) (OCons a as) (OCons b bs) = do
                  c <- getBooleanOp <$> go @env' (Eql t1 (pure a) (pure b))
                  I.and c =<< eqs rest as bs
            in BooleanOp <$> eqs ts xs ys

      Eql ColorType x y -> ((,) <$> x <*> y) >>= \case
          (ColorOp r g b, ColorOp r' g' b') -> do
            c1 <- icmp P.EQ r r'
            c2 <- icmp P.EQ g g'
            c3 <- icmp P.EQ b b'
            c12 <- I.and c1 c2
            BooleanOp <$> I.and c12 c3

      Eql t _ _ ->
        throwError ("In an equality comparison, the LLVM backend cannot handle the type " ++
                   showType t)

      NEq BooleanType x y -> ((,) <$> x <*> y) >>= \case
           (BooleanOp lhs, BooleanOp rhs) ->
             BooleanOp <$> icmp P.NE lhs rhs

      NEq IntegerType x y -> ((,) <$> x <*> y) >>= \case
           (IntegerOp lhs, IntegerOp rhs) ->
             BooleanOp <$> icmp P.NE lhs rhs

      NEq RealType x y -> ((,) <$> x <*> y) >>= \case
           (RealOp lhs, RealOp rhs) ->
             BooleanOp <$> fcmp P.ONE lhs rhs

      NEq ComplexType x y -> ((,) <$> x <*> y) >>= \case
           (ComplexOp lhsX lhsY, ComplexOp rhsX rhsY) -> do
             cX <- fcmp P.ONE lhsX rhsX
             cY <- fcmp P.ONE lhsY rhsY
             BooleanOp <$> I.or cX cY

      NEq (TupleType ts) x y -> ((,) <$> x <*> y) >>= \case
           (TupleOp xs, TupleOp ys) ->
             let nes :: forall us. TypeProxies us -> OpParts us -> OpParts us -> ReaderT (Context OperandPtr env') m Operand
                 nes TNil ONil ONil = pure (C.bit 0)
                 nes (TCons t1 rest) (OCons a as) (OCons b bs) = do
                   c <- getBooleanOp <$> go @env' (NEq t1 (pure a) (pure b))
                   I.or c =<< nes rest as bs
             in BooleanOp <$> nes ts xs ys

      NEq ColorType x y -> ((,) <$> x <*> y) >>= \case
           (ColorOp r g b, ColorOp r' g' b') -> do
             c1 <- icmp P.NE r r'
             c2 <- icmp P.NE g g'
             c3 <- icmp P.NE b b'
             c12 <- I.or c1 c2
             BooleanOp <$> I.or c12 c3

      NEq t _ _ ->
        throwError ("In an inequality comparison, the LLVM backend cannot handle the type " ++
                   showType t)

      LTI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> BooleanOp <$> icmp P.SLT lhs rhs
      LTF x y -> ((,) <$> x <*> y) >>= \case
         (RealOp lhs, RealOp rhs) -> BooleanOp <$> fcmp P.OLT lhs rhs

      AddI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> IntegerOp <$> add lhs rhs
      SubI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> IntegerOp <$> sub lhs rhs
      MulI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> IntegerOp <$> mul lhs rhs
      DivI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> IntegerOp . fst <$> euclidDivMod lhs rhs
      ModI x y -> ((,) <$> x <*> y) >>= \case
         (IntegerOp lhs, IntegerOp rhs) -> IntegerOp . snd <$> euclidDivMod lhs rhs
      NegI i -> i >>= \case
         (IntegerOp x) -> IntegerOp <$> sub (C.int32 0) x
      PowI mx my -> ((,) <$> mx <*> my) >>= \case
         (IntegerOp x, IntegerOp n) -> IntegerOp <$> intPow x n
      AbsI i -> i >>= \case
        IntegerOp x -> IntegerOp <$> call (getExtern "absi") [(x, []), (C.bit 0, [])]

      AddF x y -> ((,) <$> x <*> y) >>= \case
          (RealOp lhs, RealOp rhs) -> RealOp <$> fadd lhs rhs
      SubF x y -> ((,) <$> x <*> y) >>= \case
          (RealOp lhs, RealOp rhs) -> RealOp <$> fsub lhs rhs
      MulF x y -> ((,) <$> x <*> y) >>= \case
          (RealOp lhs, RealOp rhs) -> RealOp <$> fmul lhs rhs
      DivF x y -> ((,) <$> x <*> y) >>= \case
          (RealOp lhs, RealOp rhs) -> RealOp <$> fdiv lhs rhs
      -- (as Language.Value.Arithmetic's euclidModReal: frem is fmod)
      ModF x y -> ((,) <$> x <*> y) >>= \case
          (RealOp lhs, RealOp rhs) -> do
            m <- frem lhs rhs
            bNeg <- fcmp P.OLT rhs (C.double 0.0)
            negB <- fsub (C.double 0.0) rhs
            absB <- select bNeg negB rhs
            mNeg <- fcmp P.OLT m (C.double 0.0)
            m' <- fadd m absB
            rounded <- fcmp P.OEQ m' absB
            m'' <- select rounded (C.double 0.0) m'
            r <- select mNeg m'' m
            bZero <- fcmp P.OEQ rhs (C.double 0.0)
            RealOp <$> select bZero (C.double 0.0) r
      NegF r -> r >>= \case
          (RealOp x) -> RealOp <$> fsub (C.double 0.0) x

      AddC x y -> ((,) <$> x <*> y) >>= \case
          (ComplexOp lx ly, ComplexOp rx ry) -> ComplexOp <$> fadd lx rx
                                                          <*> fadd ly ry
      SubC x y -> ((,) <$> x <*> y) >>= \case
          (ComplexOp lx ly, ComplexOp rx ry) -> ComplexOp <$> fsub lx rx
                                                          <*> fsub ly ry
      MulC x y -> ((,) <$> x <*> y) >>= \case
          (ComplexOp lx ly, ComplexOp rx ry) -> do
            xx <- fmul lx rx
            yy <- fmul ly ry
            xy <- fmul lx ry
            yx <- fmul ly rx
            ComplexOp <$> fsub xx yy <*> fadd xy yx

      DivC x y -> ((,) <$> x <*> y) >>= \case
          (ComplexOp lx ly, ComplexOp rx ry) -> do
            rx2 <- fmul rx rx
            ry2 <- fmul ry ry
            r2 <- fadd rx2 ry2
            xx <- fmul lx rx
            yy <- fmul ly ry
            xy <- fmul lx ry
            yx <- fmul ly rx
            zx <- fadd xx yy
            zy <- fsub yx xy
            ComplexOp <$> fdiv zx r2 <*> fdiv zy r2

      NegC z -> z >>= \case
        ComplexOp x y -> ComplexOp <$> fsub (C.double 0.0) x
                                   <*> fsub (C.double 0.0) y

      ConjC z -> z >>= \case
        ComplexOp x y -> ComplexOp x <$> fsub (C.double 0.0) y

      -- (llvm.round rounds a half away from zero, as
      -- Language.Value.Arithmetic's roundHalfAway)
      RoundF r -> r >>= \case
        (RealOp x) -> IntegerOp <$>
          (call (getExtern "round") [(x, [])] >>= toInt32 getExtern)

      FloorF r -> r >>= \case
        (RealOp x) -> IntegerOp <$>
          (call (getExtern "floor") [(x, [])] >>= toInt32 getExtern)

      CeilingF r -> r >>= \case
        (RealOp x) -> IntegerOp <$>
          (call (getExtern "ceil") [(x, [])] >>= toInt32 getExtern)

      AbsF r -> r >>= \case
        (RealOp x)  -> RealOp <$> call (getExtern "fabs") [(x, [])]
      SqrtF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "sqrt") [(x, [])]
      PowF r1 r2 -> ((,) <$> r1 <*> r2) >>= \case
         (RealOp x, RealOp y) ->
           RealOp <$> call (getExtern "pow") [(x, []), (y, [])]
      LogF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "log") [(x, [])]
      ExpF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "exp") [(x, [])]
      CosF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "cos") [(x, [])]
      SinF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "sin") [(x, [])]
      TanF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "tan") [(x, [])]
      SinhF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "sinh") [(x, [])]
      CoshF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "cosh") [(x, [])]
      TanhF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "tanh") [(x, [])]
      ArcsinF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "asin") [(x, [])]
      ArccosF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "acos") [(x, [])]
      ArctanF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "atan") [(x, [])]
      Arctan2F r1 r2 -> ((,) <$> r1 <*> r2) >>= \case
        (RealOp y, RealOp x) ->
          RealOp <$> call (getExtern "atan2") [(y, []), (x, [])]
      ArcsinhF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "asinh") [(x, [])]
      ArccoshF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "acosh") [(x, [])]
      ArctanhF r -> r >>= \case
         (RealOp x) -> RealOp <$> call (getExtern "atanh") [(x, [])]

      -- (hypot, so |z| neither overflows nor underflows)
      AbsC z -> z >>= \case
        ComplexOp x y -> RealOp <$> call (getExtern "hypot") [(x, []), (y, [])]

      ArgC z -> z >>= \case
        ComplexOp x y -> RealOp <$> call (getExtern "atan2") [(y, []), (x, [])]

      ExpC z -> z >>= \case
        ComplexOp x y -> do
          ex <- call (getExtern "exp") [(x, [])]
          cy <- call (getExtern "cos") [(y, [])]
          sy <- call (getExtern "sin") [(y, [])]
          ComplexOp <$> fmul ex cy <*> fmul ex sy

      LogC z -> z >>= \case
        ComplexOp x y -> do
          xx <- fmul x x
          yy <- fmul y y
          norm2 <- fadd xx yy
          logNorm2 <- call (getExtern "log") [(norm2, [])]
          ComplexOp <$> fmul (C.double 0.5) logNorm2
                    <*> call (getExtern "atan2") [(y, []), (x, [])]

      CosC z -> z >>= \case
        ComplexOp x y -> do
          cosX  <- call (getExtern "cos")  [(x, [])]
          coshY <- call (getExtern "cosh") [(y, [])]
          sinX  <- call (getExtern "sin")  [(x, [])]
          sinhY <- call (getExtern "sinh") [(y, [])]
          yy <- fmul sinX sinhY
          ComplexOp <$> fmul cosX coshY <*> fsub (C.double 0.0) yy

      SinC z -> z >>= \case
        ComplexOp x y -> do
          cosX  <- call (getExtern "cos")  [(x, [])]
          coshY <- call (getExtern "cosh") [(y, [])]
          sinX  <- call (getExtern "sin")  [(x, [])]
          sinhY <- call (getExtern "sinh") [(y, [])]
          ComplexOp <$> fmul sinX coshY <*> fmul cosX sinhY

      -- z^p is exp(p log z), except where that gives NaN but the
      -- interpreter (Data.Complex's (**)) doesn't: z^0 is 1, and at
      -- z = 0 (where log z = -inf) the result is 0, inf, or NaN as
      -- Re p is positive, negative, or zero.
      PowC z p -> z >>= \zOp@(ComplexOp zx zy) -> p >>= \pOp@(ComplexOp px py) -> do
        go (ExpC (go (MulC (pure pOp) (go (LogC (pure zOp)))))) >>= \(ComplexOp gx gy) -> do
          let inf = C.double (1 / 0)
              nan = C.double (0 / 0)
          zIsZero <- bothZero zx zy
          pIsZero <- bothZero px py
          rePos <- fcmp P.OGT px (C.double 0)
          reNeg <- fcmp P.OLT px (C.double 0)
          atZeroX <- select rePos (C.double 0) =<< select reNeg inf nan
          atZeroY <- select rePos (C.double 0) =<< select reNeg (C.double 0) nan
          rx <- select pIsZero (C.double 1) =<< select zIsZero atZeroX gx
          ry <- select pIsZero (C.double 0) =<< select zIsZero atZeroY gy
          pure (ComplexOp rx ry)

      -- The principal square root, computed as Data.Complex's sqrt does
      -- (exp (log z / 2) would give NaN at 0, and lose accuracy):
      -- with u = sqrt((|z| + |x|) / 2) and v = |y| / 2u, sqrt z is
      -- u + iv for x >= 0, v + iu for x < 0, conjugated for y < 0.
      SqrtC z -> z >>= \case
        ComplexOp x y -> do
          -- (hypot, so |z| neither overflows nor underflows)
          norm <- call (getExtern "hypot") [(x, []), (y, [])]
          absX <- call (getExtern "fabs") [(x, [])]
          absY <- call (getExtern "fabs") [(y, [])]
          halfSum <- fmul (C.double 0.5) =<< fadd norm absX
          u <- call (getExtern "sqrt") [(halfSum, [])]
          v <- fdiv absY =<< fmul (C.double 2) u
          xNeg <- fcmp P.OLT x (C.double 0)
          re <- select xNeg v u
          im0 <- select xNeg u v
          yNeg <- fcmp P.OLT y (C.double 0)
          negIm0 <- fsub (C.double 0) im0
          im <- select yNeg negIm0 im0
          isZero <- bothZero x y
          ComplexOp <$> select isZero (C.double 0) re
                    <*> select isZero (C.double 0) im

      TanC z -> z >>= \case
        ComplexOp x y -> do
          tanX <- call (getExtern "tan") [(x, [])]
          tanhY  <- call (getExtern "tanh")  [(y, [])]
          tanX_tanhY <- fmul tanX tanhY
          tanX2_tanhY <- fmul tanX tanX_tanhY
          tanX_tanhY2 <- fmul tanhY tanX_tanhY
          tanX2_tanhY2 <- fmul tanX tanX_tanhY2
          denominator <- fadd (C.double 1) tanX2_tanhY2
          realNumerator <- fsub tanX tanX_tanhY2
          imagNumerator <- fadd tanhY tanX2_tanhY
          ComplexOp <$> fdiv realNumerator denominator
                    <*> fdiv imagNumerator denominator

      SinhC z -> z >>= \case
        ComplexOp x y -> do
          sinhX <- call (getExtern "sinh") [(x, [])]
          cosY  <- call (getExtern "cos")  [(y, [])]
          coshX <- call (getExtern "cosh") [(x, [])]
          sinY  <- call (getExtern "sin")  [(y, [])]
          ComplexOp <$> fmul sinhX cosY <*> fmul coshX sinY

      CoshC z -> z >>= \case
        ComplexOp x y -> do
          coshX <- call (getExtern "cosh") [(x, [])]
          cosY  <- call (getExtern "cos")  [(y, [])]
          sinhX <- call (getExtern "sinh") [(x, [])]
          sinY  <- call (getExtern "sin")  [(y, [])]
          ComplexOp <$> fmul coshX cosY <*> fmul sinhX sinY

      TanhC z -> z >>= \case
        ComplexOp x y -> do
          tanhX <- call (getExtern "tanh") [(x, [])]
          tanY  <- call (getExtern "tan")  [(y, [])]
          tanhX_tanY <- fmul tanhX tanY
          tanhX2_tanY <- fmul tanhX tanhX_tanY
          tanhX_tanY2 <- fmul tanY tanhX_tanY
          tanhX2_tanY2 <- fmul tanhX tanhX_tanY2
          denominator <- fadd (C.double 1) tanhX2_tanY2
          realNumerator <- fadd tanhX tanhX_tanY2
          imagNumerator <- fsub tanY tanhX2_tanY
          ComplexOp <$> fdiv realNumerator denominator
                    <*> fdiv imagNumerator denominator


------------------------------------------------------------------------
-- List IR helpers
------------------------------------------------------------------------

-- | A list literal: one block, its elements pre-evaluated. A literal has a
-- known length, so there is a single up-front check that the block fits in
-- the arena: if not, set the overflow flag (pixel goes magenta) and give
-- the empty list. (The check, the arena bump, and every element's offset are
-- each emitted once: a chain of per-element allocations, each with its own
-- overflow check, gave LLVM a chain of pointer @select@s as long as the
-- literal, and its alias analysis took time superlinear in that length.)
buildLitList :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
             => ArenaState -> TypeProxy t -> [Op t] -> m (Op ('ListT t))
buildLitList arena ty elems = mdo
  let n = length elems
      stride = listElemStride ty
  headSlot <- alloca (AST.ptr AST.i8) Nothing 0
  store headSlot 0 nullI8Ptr

  bump    <- load (asBumpAlloca arena) 0
  needEnd  <- gep bump [C.int64 (fromIntegral (8 + stride * n))]
  overflow <- icmp IP.UGT needEnd (asArenaEnd arena)   -- unsigned pointer compare
  condBr overflow litOverflow litBuild

  litOverflow <- block `named` "lit_overflow"
  store (asOverflowFlag arena) 0 (C.bit 1)
  br litDone

  litBuild <- block `named` "lit_build"
  store (asBumpAlloca arena) 0 needEnd
  lenPtr <- bitcast bump (AST.ptr AST.i32)
  store lenPtr 0 (C.int32 (fromIntegral n))
  forM_ (zip [0 :: Int ..] elems) $ \(k, elemOp) -> do
    slot <- gep bump [C.int64 (fromIntegral (stride * k))]
    storeListElem ty slot elemOp
  store headSlot 0 bump
  br litDone

  litDone <- block `named` "lit_done"
  ListOp <$> load headSlot 0

-- | A loop over @k = 0 .. n - 1@ (i32s), running the body with @k@; the
-- body says whether to go on.
forIndex :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
         => String -> Operand -> (Operand -> m Operand) -> m ()
forIndex nm n body = do
  kSlot <- alloca AST.i32 Nothing 0
  store kSlot 0 (C.int32 0)
  mdo
    br loopHead
    loopHead <- block `named` fromString (nm ++ "_head")
    k <- load kSlot 0
    more <- icmp P.SLT k n
    condBr more loopBody loopExit
    loopBody <- block `named` fromString (nm ++ "_body")
    goOn <- body k
    add k (C.int32 1) >>= store kSlot 0
    condBr goOn loopHead loopExit
    loopExit <- block `named` fromString (nm ++ "_exit")
    pure ()

-- | A new list of the given length (an i32), filled in by @fill@ (given the
-- block) when the length is positive and the block fits in the arena;
-- otherwise the empty list (with the overflow flag set if it didn't fit).
withNewList :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
            => ArenaState -> TypeProxy t -> String -> Operand -> (Operand -> m ())
            -> m Operand
withNewList arena ty nm n fill = do
  resultSlot <- alloca (AST.ptr AST.i8) Nothing 0
  store resultSlot 0 nullI8Ptr
  mdo
    positive <- icmp P.SGT n (C.int32 0)
    condBr positive allocB doneB
    allocB <- block `named` fromString (nm ++ "_alloc")
    base <- listAlloc arena ty n
    fits <- icmp P.NE base nullI8Ptr
    condBr fits fillB doneB
    fillB <- block `named` fromString (nm ++ "_fill")
    fill base
    store resultSlot 0 base
    br doneB
    doneB <- block `named` fromString (nm ++ "_done")
    pure ()
  load resultSlot 0

-- | Several lists one after the other, copied into one new list.
buildJoin :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
          => (String -> Operand) -> ArenaState -> TypeProxy t -> [Operand] -> m (Op ('ListT t))
buildJoin getExtern arena ty inputs = do
  lens <- mapM listLength inputs
  total <- foldM add (C.int32 0) lens
  let stride = fromIntegral (listElemStride ty)
  fmap ListOp $ withNewList arena ty "join" total $ \base -> do
    _ <- foldM (\offset (input, len) -> mdo
                  -- (an empty input may be null: copy nothing from it)
                  nonEmpty <- icmp P.SGT len (C.int32 0)
                  condBr nonEmpty copyB nextB
                  copyB <- block `named` "join_copy"
                  dst <- listSlot ty base offset >>= \s -> gep s [C.int64 8]
                  src <- gep input [C.int64 8]
                  bytes <- sext len AST.i64 >>= (`mul` C.int64 stride)
                  _ <- call (getExtern "memcpy") [(dst, []), (src, []), (bytes, []), (C.bit 0, [])]
                  br nextB
                  nextB <- block `named` "join_next"
                  add offset len)
               (C.int32 0) (zip inputs lens)
    pure ()

-- | Filter: keep the elements where the predicate callback gives 0 (false).
-- The result has room for every element; its length is what was kept.
buildFilter :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
            => ArenaState -> TypeProxy t -> Operand -> PtrOp t
            -> (PtrOp t -> m Operand)   -- ^ predicate; keep when result = 0
            -> m (Op ('ListT t))
buildFilter arena ty input elemSlot predCb = do
  len <- listLength input
  countSlot <- alloca AST.i32 Nothing 0
  store countSlot 0 (C.int32 0)
  result <- withNewList arena ty "filter" len $ \base -> do
    forIndex "filter" len $ \k -> mdo
      elemOp <- listSlot ty input k >>= loadListElem ty
      storeOperand elemOp elemSlot
      shouldRemove <- predCb elemSlot
      condBr shouldRemove nextB keepB
      keepB <- block `named` "filter_keep"
      count <- load countSlot 0
      listSlot ty base count >>= \s -> storeListElem ty s elemOp
      add count (C.int32 1) >>= store countSlot 0
      br nextB
      nextB <- block `named` "filter_next"
      pure (C.bit 1)
    count <- load countSlot 0
    lenPtr <- bitcast base (AST.ptr AST.i32)
    store lenPtr 0 count
  -- nothing kept: the empty list
  count <- load countSlot 0
  none <- icmp P.EQ count (C.int32 0)
  ListOp <$> select none nullI8Ptr result

-- | Map: apply a callback to every element, building a new list with the results.
buildMap :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
         => ArenaState -> TypeProxy t1 -> TypeProxy t2 -> Operand -> PtrOp t1
         -> (PtrOp t1 -> m (Op t2))   -- ^ transform callback
         -> m (Op ('ListT t2))
buildMap arena ty1 ty2 input elemSlot transformCb = do
  len <- listLength input
  fmap ListOp $ withNewList arena ty2 "map" len $ \base ->
    forIndex "map" len $ \k -> do
      elemOp <- listSlot ty1 input k >>= loadListElem ty1
      storeOperand elemOp elemSlot
      outOp <- transformCb elemSlot
      listSlot ty2 base k >>= \s -> storeListElem ty2 s outOp
      pure (C.bit 1)

-- | Find: return first element where the predicate callback returns 1 (true),
-- or the default value if no element matches.
buildFind :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
          => ArenaState -> TypeProxy t -> Operand -> PtrOp t -> Op t
          -> (PtrOp t -> m Operand)  -- ^ predicate callback
          -> m (Op t)
buildFind _arena ty input elemSlot defOp predCb = do
  resultSlot <- allocaOp ty
  storeOperand defOp resultSlot
  len <- listLength input
  forIndex "find" len $ \k -> mdo
    elemOp <- listSlot ty input k >>= loadListElem ty
    storeOperand elemOp elemSlot
    matched <- predCb elemSlot
    condBr matched foundB nextB
    foundB <- block `named` "find_found"
    storeOperand elemOp resultSlot
    br nextB
    nextB <- block `named` "find_next"
    I.xor matched (C.bit 1)   -- go on while not found
  derefOperand resultSlot

-- | A list's length: its header (0 for the empty list).
buildLength :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
            => Operand -> m (Op 'IntegerT)
buildLength input = IntegerOp <$> listLength input

-- | 1-based list indexing.  For cyclic = False: positive indices count from
-- the front, negative from the back.  For cyclic = True: wraps around.
-- Out-of-bounds (and indexing an empty list) sets the index-error flag, which
-- the renderer surfaces as a magenta pixel, and which makes a tool fail.  This mirrors the interpreter, which
-- terminates on out-of-range indices (see LANGUAGE.md); a JIT pixel kernel
-- can't abort per pixel, so we signal instead of silently returning a value.
buildIndex :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
           => ArenaState -> TypeProxy t -> Bool -> Operand -> Operand
           -> m (Op t)
buildIndex arena ty cyclic input iOp = do
  resultSlot <- allocaOp ty
  len <- listLength input
  (step, inRange) <-
    if cyclic
      then do
        -- step = ((i - 1) mod len + len) mod len   (handles any sign);
        -- only the empty list is out of range
        isEmpty <- icmp P.EQ len (C.int32 0)
        safeLen <- select isEmpty (C.int32 1) len
        i1   <- sub iOp (C.int32 1)
        r    <- srem i1 safeLen
        r'   <- add r safeLen
        step <- srem r' safeLen
        ok   <- icmp P.NE len (C.int32 0)
        pure (step, ok)
      else do
        -- i >= 1: step = i - 1 (0-based from front)
        -- i <= 0 (incl. negative): step = len + i  (0-based from back)
        isNeg   <- icmp P.SLE iOp (C.int32 0)
        posStep <- sub iOp (C.int32 1)
        negStep <- add len iOp
        step    <- select isNeg negStep posStep
        ok      <- icmp IP.ULT step len   -- 0 <= step < len
        pure (step, ok)
  mdo
    condBr inRange elemBb oobBb
    oobBb <- block `named` "index_oob"
    store (asIndexError arena) 0 (C.bit 1)    -- out-of-bounds → signal
    br mergeBb                                 -- resultSlot stays zero-initialised
    elemBb <- block `named` "index_elem"
    e <- listSlot ty input step >>= loadListElem ty
    storeOperand e resultSlot
    br mergeBb
    mergeBb <- block `named` "index_merge"
    pure ()
  derefOperand resultSlot

-- | The elements of a table's slice with one @*@ (see 'buildSliceView'),
-- as a list in the arena; out of range sets the index-error flag, and
-- gives the empty list.
buildTableSliceRead :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
                    => ArenaState -> TypeProxy t -> Operand -> [Maybe Operand] -> m (Op ('ListT t))
buildTableSliceRead arena ty desc ixs = do
  size <- elemBytes ty
  (inRange, base, spans) <- buildSliceView desc ixs
  (count, stride) <- case spans of
    [span1] -> pure span1
    _ -> throwError "internal error: a slice read as a list has one `*`"
  resultSlot <- alloca (AST.ptr AST.i8) Nothing 0
  store resultSlot 0 nullI8Ptr
  mdo
    condBr inRange readB badB
    readB <- block `named` "slice_read"
    lst <- withNewList arena ty "slice" count $ \out ->
      forIndex "slice" count $ \i -> do
        cell <- mul i stride >>= add base
        elems <- loadTableElems desc
        byteOffset <- sext cell AST.i64 >>= (`mul` C.int64 size)
        p <- gep elems [byteOffset]
        v <- loadElemAt ty p
        listSlot ty out i >>= \s -> storeListElem ty s v
        pure (C.bit 1)
    store resultSlot 0 lst
    br sliceExit
    badB <- block `named` "slice_out_of_range"
    store (asIndexError arena) 0 (C.bit 1)
    br sliceExit
    sliceExit <- block `named` "slice_exit"
    pure ()
  ListOp <$> load resultSlot 0

-- | A table's elements (an @i8*@), from its descriptor.
loadTableElems :: (MonadModuleBuilder m, MonadIRBuilder m) => Operand -> m Operand
loadTableElems desc = do
  p <- bitcast desc (AST.ptr (AST.ptr AST.i8))
  load p 0

-- | Build an integer range list [lo..hi] in the arena.
buildRange :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m, MonadFix m)
           => ArenaState -> Operand -> Operand -> m (Op ('ListT 'IntegerT))
buildRange arena loOp hiOp = do
  n <- sub hiOp loOp >>= add (C.int32 1)
  fmap ListOp $ withNewList arena IntegerType "range" n $ \base ->
    forIndex "range" n $ \k -> do
      v <- add loOp k
      listSlot IntegerType base k >>= \s -> storeListElem IntegerType s (IntegerOp v)
      pure (C.bit 1)

-- | A real as a 32-bit integer, saturating, as the wasm and GPU backends:
-- NaN is 0, and a real beyond the integers' range is the nearest end of it
-- (fptosi would be poison for both).
toInt32 :: (MonadModuleBuilder m, MonadIRBuilder m)
        => (String -> Operand) -> Operand -> m Operand
toInt32 getExtern' x = call (getExtern' "fptosi_sat") [(x, [])]

-- | Euclidean division of 32-bit integers, as Language.Value.Arithmetic's
-- euclidDiv and euclidMod: the quotient and the remainder, in [0, |b|).
-- Dividing by 0 gives 0 both ways, and the smallest integer divided by -1
-- wraps to itself, where sdiv and srem would be undefined.
euclidDivMod :: (MonadModuleBuilder m, MonadIRBuilder m)
             => Operand -> Operand -> m (Operand, Operand)
euclidDivMod a b = do
  bZero <- icmp P.EQ b (C.int32 0)
  bMinus1 <- icmp P.EQ b (C.int32 (-1))
  special <- I.or bZero bMinus1
  -- (dividing by 1 instead, in the special cases: the remainder is then 0)
  safeB <- select special (C.int32 1) b
  q <- sdiv a safeB
  r <- srem a safeB
  rNeg <- icmp P.SLT r (C.int32 0)
  bNeg <- icmp P.SLT safeB (C.int32 0)
  -- (r - b for a negative b, not r + |b|, which can overflow)
  rMinusB <- sub r safeB
  rPlusB <- add r safeB
  rFixed <- select bNeg rMinusB rPlusB
  qPlus1 <- add q (C.int32 1)
  qMinus1 <- sub q (C.int32 1)
  qFixed <- select bNeg qPlus1 qMinus1
  r' <- select rNeg rFixed r
  q' <- select rNeg qFixed q
  negA <- sub (C.int32 0) a
  q'' <- select bMinus1 negA =<< select bZero (C.int32 0) q'
  pure (q'', r')


-- | Emit a loop computing @base ^ expo@ by repeated multiplication. This
-- replaces a bogus @llvm.powi.i32@ "intrinsic" (LLVM's @llvm.powi@ only takes
-- a floating-point base, so the old declaration produced garbage when
-- actually called). A negative exponent gives what the interpreter's
-- 'Language.Value.Evaluator.intPower' does: the fraction rounded toward
-- zero, so 1 for a base of 1, 1 or -1 for -1 (by the exponent's parity),
-- and 0 otherwise.
intPow :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
       => Operand -> Operand -> m Operand
intPow base expo = mdo
  resultSlot <- alloca AST.i32 Nothing 0
  store resultSlot 0 (C.int32 1)
  eSlot <- alloca AST.i32 Nothing 0
  store eSlot 0 expo
  br powHead
  powHead <- block `named` "ipow_head"
  e <- load eSlot 0
  cont <- icmp P.SGT e (C.int32 0)
  condBr cont powBody powExit
  powBody <- block `named` "ipow_body"
  r <- load resultSlot 0
  r' <- mul r base
  store resultSlot 0 r'
  e' <- sub e (C.int32 1)
  store eSlot 0 e'
  br powHead
  powExit <- block `named` "ipow_exit"
  power <- load resultSlot 0
  negative <- icmp P.SLT expo (C.int32 0)
  isOne <- icmp P.EQ base (C.int32 1)
  isMinusOne <- icmp P.EQ base (C.int32 (-1))
  parity <- I.and expo (C.int32 1)
  odd' <- icmp P.NE parity (C.int32 0)
  minusOnePower <- select odd' (C.int32 (-1)) (C.int32 1)
  fraction <- select isMinusOne minusOnePower (C.int32 0) >>= select isOne (C.int32 1)
  select negative fraction power

-- | Declare an external function that only computes its result from its
-- arguments (a math function), so that LLVM may delete, merge, or hoist
-- calls to it like any other arithmetic. llvm-hs's 'extern' declares
-- functions with no attributes, and even replaces the ones LLVM gives its
-- own intrinsics (@llvm.exp.f64@ and so on), so without these LLVM must
-- assume each call writes memory: a computation whose value is never
-- used still ran, if it called a math function. (Like clang with
-- -fno-math-errno: nothing here reads errno.)
pureExtern :: MonadModuleBuilder m => Name -> [AST.Type] -> AST.Type -> m Operand
pureExtern nm argtys retty = do
  emitDefn $ AST.GlobalDefinition $ case G.functionDefaults of
    f@G.Function{} -> f
      { G.name               = nm
      , G.linkage            = L.External
      , G.parameters         = ([G.Parameter ty (AST.mkName "") [] | ty <- argtys], False)
      , G.returnType         = retty
      , G.functionAttributes = map Right [FA.ReadNone, FA.NoUnwind, FA.WillReturn]
      }
    other -> other
  pure $ ConstantOperand $ AC.GlobalReference (AST.ptr (AST.FunctionType retty argtys False)) nm

getGetExtern :: (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
             => m (String -> Operand)
getGetExtern = do
  es <- mapM (\(name, getter) -> (name,) <$> getter) $
    [ ("absi", pureExtern "llvm.abs.i32" [AST.i32, AST.i1] AST.i32)
    , ("trunc", pureExtern "llvm.trunc.f64" [AST.double] AST.double)
    , ("floor", pureExtern "llvm.floor.f64" [AST.double] AST.double)
    , ("round", pureExtern "llvm.round.f64" [AST.double] AST.double)
    , ("fptosi_sat", pureExtern "llvm.fptosi.sat.i32.f64" [AST.double] AST.i32)
    , ("ceil", pureExtern "llvm.ceil.f64" [AST.double] AST.double)
    , ("log", pureExtern "llvm.log.f64" [AST.double] AST.double)
    , ("exp", pureExtern "llvm.exp.f64" [AST.double] AST.double)
    , ("pow", pureExtern "llvm.pow.f64" [AST.double, AST.double] AST.double)
    , ("cos", pureExtern "llvm.cos.f64" [AST.double] AST.double)
    , ("sin", pureExtern "llvm.sin.f64" [AST.double] AST.double)
    , ("tan", pureExtern "tan" [AST.double] AST.double)
    , ("acos", pureExtern "acos" [AST.double] AST.double)
    , ("asin", pureExtern "asin" [AST.double] AST.double)
    , ("atan", pureExtern "atan" [AST.double] AST.double)
    , ("atan2", pureExtern "atan2" [AST.double, AST.double] AST.double)
    , ("hypot", pureExtern "hypot" [AST.double, AST.double] AST.double)
    , ("sqrt", pureExtern "llvm.sqrt.f64" [AST.double] AST.double)
    , ("fabs", pureExtern "llvm.fabs.f64" [AST.double] AST.double)
    , ("cosh", pureExtern "cosh" [AST.double] AST.double)
    , ("sinh", pureExtern "sinh" [AST.double] AST.double)
    , ("tanh", pureExtern "tanh" [AST.double] AST.double)
    , ("acosh", pureExtern "acosh" [AST.double] AST.double)
    , ("asinh", pureExtern "asinh" [AST.double] AST.double)
    , ("atanh", pureExtern "atanh" [AST.double] AST.double)
    , ("strlen", extern "strlen" [AST.ptr AST.i8] AST.i64)
    , ("memcpy", extern "llvm.memcpy.p0i8.p0i8.i64"
                   [AST.ptr AST.i8, AST.ptr AST.i8, AST.i64, AST.i1] AST.void)
    , ("stacksave", extern "llvm.stacksave" [] (AST.ptr AST.i8))
    , ("stackrestore", extern "llvm.stackrestore" [AST.ptr AST.i8] AST.void)
    ]
  let m = Map.fromList es
  pure (m Map.!)

------------------------------------------------------------------------
-- Text
------------------------------------------------------------------------

-- | Allocate a text buffer of the given (i64) size in the arena, and fill it
-- if the allocation succeeded. Text that doesn't fit becomes the empty
-- string (and the arena's overflow flag is set, as for lists).
withTextBuffer :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
               => ArenaState
               -> Operand              -- ^ i64 size, including the NUL
               -> (Operand -> m ())    -- ^ fill the (i8*) buffer
               -> m (Op 'TextT)
withTextBuffer arena size fill = mdo
  buf <- arenaAllocDyn arena size
  isNull <- icmp P.EQ buf nullI8Ptr
  entryBb <- currentBlock
  condBr isNull mergeBb fillBb

  fillBb <- block `named` "text_fill"
  fill buf
  fillEnd <- currentBlock
  br mergeBb

  mergeBb <- block `named` "text_done"
  TextOp <$> phi [(asEmptyText arena, entryBb), (buf, fillEnd)]

-- | A text literal: a pointer to a module-private constant holding it.
-- Texts are never changed in place, and every text a call produces is read
-- back (or dropped) before its module goes away, so a literal needn't be
-- copied into the arena. (Copying it, with an overflow check per literal,
-- made a list of many text literals slow to compile: see 'buildLitList'.)
textLiteral :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
            => ArenaState -> String -> m (Op 'TextT)
textLiteral _arena str = do
  let bytes = utf8Bytes str ++ [0]
      n = length bytes
      ty = AST.ArrayType (fromIntegral n) AST.i8
  -- A name no other definition in this module has: the definitions so far,
  -- counted.
  k <- liftModuleState (gets (length . getSnocList . builderDefs))
  let nm = AST.Name (fromString ("fs.text." ++ show k))
  emitDefn $ AST.GlobalDefinition G.GlobalVariable
    { G.name            = nm
    , G.linkage         = L.Private
    , G.visibility      = V.Default
    , G.dllStorageClass = Nothing
    , G.threadLocalMode = Nothing
    , G.unnamedAddr     = Just G.GlobalAddr
    , G.isConstant      = True
    , G.type'           = ty
    , G.addrSpace       = AS.AddrSpace 0
    , G.initializer     = Just (AC.Array AST.i8 (map (AC.Int 8 . fromIntegral) bytes))
    , G.section         = Nothing
    , G.comdat          = Nothing
    , G.alignment       = 0
    , G.metadata        = []
    }
  pure $ TextOp $ ConstantOperand $
    AC.GetElementPtr True (AC.GlobalReference (AST.ptr ty) nm) [AC.Int 32 0, AC.Int 32 0]

-- | The concatenation of several texts.
concatText :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
           => (String -> Operand) -> ArenaState -> [Operand] -> m (Op 'TextT)
concatText getExtern arena parts = do
  lens <- mapM (\p -> call (getExtern "strlen") [(p, [])]) parts
  total <- foldM add (C.int64 1) lens
  withTextBuffer arena total $ \buf -> do
    end <- foldM (\offset (p, len) -> do
                    dst <- gep buf [offset]
                    _ <- call (getExtern "memcpy") [(dst, []), (p, []), (len, []), (C.bit 0, [])]
                    add offset len)
                 (C.int64 0) (zip parts lens)
    nul <- gep buf [end]
    store nul 0 (C.int8 0)

-- | The text form of a number, written by the host's formatter (so that it
-- matches the interpreter's exactly).
formatNumber :: (MonadModuleBuilder m, MonadIRBuilder m, MonadFix m)
             => ArenaState -> Operand -> Integer -> Operand -> Operand -> m (Op 'TextT)
formatNumber arena fmt tag x y =
  withTextBuffer arena (C.int64 textNumberCapacity) $ \buf ->
    void $ call fmt [ (C.int8 tag, []), (x, []), (y, []), (buf, [])
                    , (C.int32 textNumberCapacity, []) ]

-- | The value of an if/then/else, at the block where its two branches
-- meet: a @phi@ for each operand making it up.
mergeBranches :: forall m t. (MonadModuleBuilder m, MonadIRBuilder m, MonadError String m)
              => TypeProxy t -> (Op t, Name) -> (Op t, Name) -> m (Op t)
mergeBranches ty (a, aEnd) (b, bEnd) = case ty of
  BooleanType -> case (a, b) of (BooleanOp x, BooleanOp y) -> BooleanOp <$> merge x y
  IntegerType -> case (a, b) of (IntegerOp x, IntegerOp y) -> IntegerOp <$> merge x y
  RealType    -> case (a, b) of (RealOp x, RealOp y) -> RealOp <$> merge x y
  ComplexType -> case (a, b) of
    (ComplexOp x1 y1, ComplexOp x2 y2) -> ComplexOp <$> merge x1 x2 <*> merge y1 y2
  ColorType -> case (a, b) of
    (ColorOp r1 g1 b1, ColorOp r2 g2 b2) -> ColorOp <$> merge r1 r2 <*> merge g1 g2 <*> merge b1 b2
  TextType -> case (a, b) of (TextOp x, TextOp y) -> TextOp <$> merge x y
  -- (a list, or a table, is a pointer: lists are never changed in place,
  -- so either branch's can be the result)
  ListType _ -> case (a, b) of (ListOp x, ListOp y) -> ListOp <$> merge x y
  TableType{} -> case (a, b) of (TableOp x, TableOp y) -> TableOp <$> merge x y
  TupleType ts -> case (a, b) of
    (TupleOp xs, TupleOp ys) ->
      let merges :: forall us. TypeProxies us -> OpParts us -> OpParts us -> m (OpParts us)
          merges TNil ONil ONil = pure ONil
          merges (TCons t1 rest) (OCons x xs') (OCons y ys') =
            OCons <$> mergeBranches t1 (x, aEnd) (y, bEnd) <*> merges rest xs' ys'
      in TupleOp <$> merges ts xs ys
  _ -> throwError ("In an if/then/else expression, the LLVM backend cannot handle the type "
                   ++ showType ty)
  where
    merge :: Operand -> Operand -> m Operand
    merge x y = phi [(x, aEnd), (y, bEnd)]

-- | Room for any number's text form (a complex number is at most ~50 bytes).
textNumberCapacity :: Integer
textNumberCapacity = 64

-- | Whether both parts of a complex number are (exactly) zero.
bothZero :: (MonadModuleBuilder m, MonadIRBuilder m) => Operand -> Operand -> m Operand
bothZero x y = do
  xz <- fcmp P.OEQ x (C.double 0)
  yz <- fcmp P.OEQ y (C.double 0)
  I.and xz yz
