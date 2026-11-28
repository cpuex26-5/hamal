module Backend.Riscv.RegAlloc (regAlloc) where

import Backend.Riscv.Asm (Block (..), BlockId, FReg (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (SpillSlot), Stmt (..), Terminator (..), XReg (..))
import Backend.Riscv.Cfg (defsOf, unwrapOp)
import Data.Map.Strict qualified as M
import Data.Maybe (maybeToList)
import Name (Id)

xargRegs :: [XReg]
xargRegs = [A0 .. A7]

fargRegs :: [FReg]
fargRegs = [Fa0 .. Fa7]

assignRegs :: (Show b) => [a] -> [b] -> [(a, b)]
assignRegs regs args
  | length regs >= length args = zip regs args
  | otherwise = error ("assignArgs: too many arguments" <> show args)

allocInst :: (forall c. Operand c XReg FReg -> Id -> Stmt XReg FReg) -> Inst r Id Id -> ([Stmt XReg FReg], Inst r XReg FReg)
allocInst reload = \case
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
  Store (OpX x) offset addr -> Store . OpX <$> rx T0 x <*> pure offset <*> rx T1 addr
  Store (OpF f) offset addr -> Store . OpF <$> rf Ft0 f <*> pure offset <*> rx T1 addr
  Call callee xargs fargs ->
    Call
      <$> traverse (rx T0) callee
      <*> traverse (uncurry rx) (assignRegs xargRegs xargs)
      <*> traverse (uncurry rf) (assignRegs fargRegs fargs)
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
  FLw offset addr -> FLw offset <$> rx T0 addr
  FloatOfInt x -> FloatOfInt <$> rx T0 x
  IntOfFloat f -> IntOfFloat <$> rf Ft0 f
  FloatOfBits x -> FloatOfBits <$> rx T0 x
  BitsOfFloat f -> BitsOfFloat <$> rf Ft0 f
  In base -> In <$> rx T0 base
  Out base x -> Out <$> rx T0 base <*> rx T1 x
  Alloc size -> pure (Alloc size)
  AllocDyn size -> AllocDyn <$> rx T0 size
  where
    rx x ident = ([reload (OpX x) ident], x)
    rf f ident = ([reload (OpF f) ident], f)

allocFun :: FunDef Id Id -> FunDef XReg FReg
allocFun FunDef {label, ret, entry, blocks} =
  FunDef
    { label
    , ret
    , entry
    , blocks = M.mapWithKey allocBlock blocks
    }
  where
    slots = M.fromList (zip (concatMap defsOf (M.elems blocks)) (SpillSlot <$> [0 ..]))
    reload :: Operand c XReg FReg -> Id -> Stmt XReg FReg
    reload reg ident = Reload reg (slots M.! ident)
    spill :: Id -> Operand c XReg FReg -> Stmt XReg FReg
    spill ident = Spill (slots M.! ident)

    allocBlock :: BlockId -> Block c Id Id -> Block c XReg FReg
    allocBlock bid Block {xparams, fparams, body, term} = Block [] [] (prologue <> concatMap allocStmt body <> pre) term'
      where
        prologue
          | bid == entry =
              [spill xp (OpX xr) | (xr, xp) <- assignRegs xargRegs xparams]
                <> [spill fp (OpF fr) | (fr, fp) <- assignRegs fargRegs fparams]
          | otherwise = []
        (pre, term') = allocTerm term

    allocTerm :: Terminator r Id Id -> ([Stmt XReg FReg], Terminator r XReg FReg)
    allocTerm = \case
      Jump j xargs fargs ->
        ( concat [[reload (OpX T0) arg, spill prm (OpX T0)] | (arg, prm) <- zip xargs xparams]
            <> concat [[reload (OpF Ft0) arg, spill prm (OpF Ft0)] | (arg, prm) <- zip fargs fparams]
        , Jump j [] []
        )
        where
          Block {xparams, fparams} = blocks M.! j
      Br rel lhs rhs thn els -> ([reload (OpX T0) lhs, reload (OpX T1) rhs], Br rel T0 T1 thn els)
      RetUnit -> ([], RetUnit)
      Ret (OpX x) -> let reg = OpX A0 in ([reload reg x], Ret reg)
      Ret (OpF f) -> let reg = OpF Fa0 in ([reload reg f], Ret reg)
      TailCall callee _ _ -> (foldMap (\code -> [Reload (OpX T0) (slots M.! code)]) callee, TailCall (T0 <$ callee) [] [])
      Halt -> ([], Halt)

    allocStmt :: Stmt Id Id -> [Stmt XReg FReg]
    allocStmt (Let dst inst) =
      restoring
        <> [Let (retReg <$> dst) inst']
        <> maybeToList ((\d -> spill (unwrapOp d) (retReg d)) <$> dst)
      where
        (restoring, inst') = allocInst reload inst
        retReg :: Operand c Id Id -> Operand c XReg FReg
        retReg = \case
          OpX {} -> OpX A0
          OpF {} -> OpF Fa0

regAlloc :: Program Id Id -> Program XReg FReg
regAlloc (Program heapBase fundefs main) = Program heapBase (allocFun <$> fundefs) (allocFun main)
