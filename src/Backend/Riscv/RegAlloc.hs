module Backend.Riscv.RegAlloc (regAlloc) where

import Backend.Riscv.Asm (Block (..), FReg (..), FunDef (..), Inst (..), Operand (..), Program (..), XReg (..), dstOf, idOf)
import Name (Id)

xargRegs :: [XReg]
xargRegs = [A0 .. A7]

fargRegs :: [FReg]
fargRegs = [Fa0 .. Fa7]

assignRegs :: (Show b) => [a] -> [b] -> [(a, b)]
assignRegs regs args
  | length regs >= length args = zip regs args
  | otherwise = error ("assignArgs: too many arguments" <> show args)

data Restoring where
  Restoring :: Operand c XReg FReg -> Id -> Restoring

restoring :: Restoring -> Block c XReg FReg -> Block c XReg FReg
restoring (Restoring op ident) = case op of
  OpX {} -> Let (Just op) (Restore ident)
  OpF {} -> Let (Just op) (FRestore ident)

allocFun :: FunDef Id Id -> FunDef XReg FReg
allocFun FunDef {binder, xparams, fparams, rhs, ret} =
  FunDef
    { binder
    , xparams = fst <$> xpairs
    , fparams = fst <$> fpairs
    , rhs = foldr (Let Nothing) (allocBlock rhs) saves
    , ret
    }
  where
    xpairs = assignRegs xargRegs xparams
    fpairs = assignRegs fargRegs fparams
    saves = [Save i (OpX x) | (x, i) <- xpairs] <> [Save i (OpF f) | (f, i) <- fpairs]

allocInst :: Inst c Id Id -> ([Restoring], Inst c XReg FReg)
allocInst = \case
  Nop -> pure Nop
  Li imm -> pure (Li imm)
  La label -> pure (La label)
  Mv (OpX x) -> Mv . OpX <$> rx T0 x
  Mv (OpF f) -> Mv . OpF <$> rf Ft0 f
  Neg x -> Neg <$> rx T0 x
  Add lhs rhs -> Add <$> rx T0 lhs <*> rx T1 rhs
  Addi lhs imm -> Addi <$> rx T0 lhs <*> pure imm
  Xor lhs rhs -> Xor <$> rx T0 lhs <*> rx T1 rhs
  Xori lhs imm -> Xori <$> rx T0 lhs <*> pure imm
  Sub lhs rhs -> Sub <$> rx T0 lhs <*> rx T1 rhs
  Slli x shamt -> Slli <$> rx T0 x <*> pure shamt
  Srai x shamt -> Srai <$> rx T0 x <*> pure shamt
  Slt lhs rhs -> Slt <$> rx T0 lhs <*> rx T1 rhs
  Seqz x -> Seqz <$> rx T0 x
  Snez x -> Snez <$> rx T0 x
  Lw offset addr -> Lw offset <$> rx T0 addr
  Store (OpX x) addr offset -> Store . OpX <$> rx T0 x <*> rx T1 addr <*> pure offset
  Store (OpF f) addr offset -> Store . OpF <$> rf Ft0 f <*> rx T1 addr <*> pure offset
  If rel lhs rhs thn els -> If rel <$> rx T0 lhs <*> rx T1 rhs <*> pure (allocBlock thn) <*> pure (allocBlock els)
  CallDir fun xargs fargs ->
    CallDir fun
      <$> traverse (uncurry rx) (assignRegs xargRegs xargs)
      <*> traverse (uncurry rf) (assignRegs fargRegs fargs)
  CallInd code xargs fargs ->
    CallInd
      <$> rx T0 code
      <*> traverse (uncurry rx) (assignRegs xargRegs xargs)
      <*> traverse (uncurry rf) (assignRegs fargRegs fargs)
  Save dst (OpX x) -> Save dst . OpX <$> rx T0 x
  Save dst (OpF f) -> Save dst . OpF <$> rf Ft0 f
  Restore ident -> pure $ Restore ident
  FNeg f -> FNeg <$> rf Ft0 f
  FAdd lhs rhs -> FAdd <$> rf Ft0 lhs <*> rf Ft1 rhs
  FSub lhs rhs -> FSub <$> rf Ft0 lhs <*> rf Ft1 rhs
  FMul lhs rhs -> FMul <$> rf Ft0 lhs <*> rf Ft1 rhs
  Feq lhs rhs -> Feq <$> rf Ft0 lhs <*> rf Ft1 rhs
  Flt lhs rhs -> Flt <$> rf Ft0 lhs <*> rf Ft1 rhs
  Fle lhs rhs -> Fle <$> rf Ft0 lhs <*> rf Ft1 rhs
  FDiv lhs rhs -> FDiv <$> rf Ft0 lhs <*> rf Ft1 rhs
  FSqrt f -> FSqrt <$> rf Ft0 f
  FAbs f -> FAbs <$> rf Ft0 f
  -- Floor f -> Floor <$> rf Ft0 f
  FLw offset addr -> FLw offset <$> rx T0 addr
  FRestore ident -> pure $ FRestore ident
  FloatOfInt x -> FloatOfInt <$> rx T0 x
  IntOfFloat f -> IntOfFloat <$> rf Ft0 f
  FloatOfBits x -> FloatOfBits <$> rx T0 x
  BitsOfFloat f -> BitsOfFloat <$> rf Ft0 f
  In base -> In <$> rx T0 base
  Out base x -> Out <$> rx T0 base <*> rx T1 x
  Alloc size -> pure (Alloc size)
  AllocDyn size -> AllocDyn <$> rx T0 size
  where
    rx x ident = ([Restoring (OpX x) ident], x)
    rf f ident = ([Restoring (OpF f) ident], f)

allocBlock :: Block c Id Id -> Block c XReg FReg
allocBlock = \case
  Ans inst -> foldr restoring (Ans inst') rs
    where
      (rs, inst') = allocInst inst
  Let dstM inst body -> withRest . withEval . withSave $ allocBlock body
    where
      (rs, inst') = allocInst inst
      withRest b = foldr restoring b rs -- inst のために T* に値を restore
      withEval = Let (dstOf <$> dstM) inst' -- inst を実行し、必要なら A* に bind
      withSave = maybe id (\b -> Let Nothing (Save (idOf b) (dstOf b))) dstM -- 必要なら A* から save

regAlloc :: Program Id Id -> Program XReg FReg
regAlloc (Program heapBase fundefs block) = Program heapBase (allocFun <$> fundefs) (allocBlock block)
