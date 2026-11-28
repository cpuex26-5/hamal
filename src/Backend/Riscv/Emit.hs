module Backend.Riscv.Emit (emit) where

import Backend.Riscv.Asm (Block (..), BlockId (..), Callee (..), FReg (..), FunDef (..), Inst (..), Operand (..), Program (..), RegClass (..), Slot (SpillSlot), Stmt (..), Terminator (..), XReg (..))
import Backend.Riscv.Cfg (revPostOrdering)
import Basic (Rel (..))
import Buildable (Buildable (build))
import Control.Monad (unless)
import Data.ByteString.Builder qualified as BB
import Data.Foldable (for_, traverse_)
import Data.List (intersperse)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, asks, runReader)
import Effectful.Writer.Static.Local (Writer, execWriter, tell)
import Name (Label (..))

blockLabel :: BlockId -> Label
blockLabel (BlockId bid) = Local bid

newtype Frame = Frame {size :: Int}
  deriving newtype (Show)

regHp :: XReg
regHp = Gp

frameOf :: M.Map BlockId (Block c XReg FReg) -> Frame
frameOf blocks = Frame (size * 4 + 4)
  where
    size = foldl' max 0 [i | (_, Block {body}) <- M.toList blocks, Spill (SpillSlot i) _ <- body] + 1 -- 0-indexed

emitI :: (Writer BB.Builder :> es) => BB.Builder -> [BB.Builder] -> Eff es ()
emitI op args = tell $ "\t" <> op <> "\t" <> mconcat (intersperse ", " args) <> "\n"

emitL :: (Writer BB.Builder :> es) => Label -> Eff es ()
emitL label = tell $ build label <> ":\n"

memFormat :: (Buildable a) => Int -> a -> BB.Builder
memFormat offset base = BB.intDec offset <> "(" <> build base <> ")"

emitInst :: (Writer BB.Builder :> es) => Maybe (Operand c XReg FReg) -> Inst c XReg FReg -> Eff es ()
emitInst rdM = \case
  Li imm -> for_ (xreg rdM) \rd -> emitI "li" [build rd, BB.intDec imm]
  La label -> for_ (xreg rdM) \rd -> emitI "la" [build rd, build label]
  Mv rs -> case rs of
    OpX x -> for_ (xreg rdM) \rd -> unless (rd == x) $ emitI "mv" [build rd, build x]
    OpF f -> for_ (freg rdM) \rd -> unless (rd == f) $ emitI "fmv.s" [build rd, build f]
  Neg rs -> for_ (xreg rdM) \rd -> emitI "sub" [build rd, build Zero, build rs]
  Add rs1 rs2 -> for_ (xreg rdM) \rd -> emitI "add" [build rd, build rs1, build rs2]
  Addi rs1 imm -> for_ (xreg rdM) \rd -> emitI "addi" [build rd, build rs1, BB.intDec imm]
  Xor rs1 rs2 -> for_ (xreg rdM) \rd -> emitI "xor" [build rd, build rs1, build rs2]
  Xori rs1 imm -> for_ (xreg rdM) \rd -> emitI "xori" [build rd, build rs1, BB.intDec imm]
  Sub rs1 rs2 -> for_ (xreg rdM) \rd -> emitI "sub" [build rd, build rs1, build rs2]
  Slli rs imm -> for_ (xreg rdM) \rd -> emitI "slli" [build rd, build rs, BB.intDec imm]
  Srai rs imm -> for_ (xreg rdM) \rd -> emitI "srai" [build rd, build rs, BB.intDec imm]
  Slt rs1 rs2 -> for_ (xreg rdM) \rd -> emitI "slt" [build rd, build rs1, build rs2]
  Seqz rs -> for_ (xreg rdM) \rd -> emitI "sltiu" [build rd, build rs, BB.intDec 1]
  Snez rs -> for_ (xreg rdM) \rd -> emitI "sltu" [build rd, build Zero, build rs]
  Lw offset rs -> for_ (xreg rdM) \rd -> emitI "lw" [build rd, memFormat offset rs]
  Store rs offset addr -> case rs of
    OpX x -> emitI "sw" [build x, memFormat offset addr]
    OpF f -> emitI "fsw" [build f, memFormat offset addr]
  Call (Direct label) _ _ -> do
    emitI "call" [build label]
    for_ rdM \case
      OpX x -> unless (x == A0) $ emitI "mv" [build x, build A0]
      OpF f -> unless (f == Fa0) $ emitI "fmv.s" [build f, build Fa0]
  Call (Indirect code) _ _ -> do
    emitI "jalr" [build code]
    for_ rdM \case
      OpX x -> unless (x == A0) $ emitI "mv" [build x, build A0]
      OpF f -> unless (f == Fa0) $ emitI "fmv.s" [build f, build Fa0]
  FNeg rs -> for_ (freg rdM) \rd -> emitI "fneg.s" [build rd, build rs]
  FAdd lhs rhs -> for_ (freg rdM) \rd -> emitI "fadd.s" [build rd, build lhs, build rhs]
  FSub lhs rhs -> for_ (freg rdM) \rd -> emitI "fsub.s" [build rd, build lhs, build rhs]
  FMul lhs rhs -> for_ (freg rdM) \rd -> emitI "fmul.s" [build rd, build lhs, build rhs]
  FDiv lhs rhs -> for_ (freg rdM) \rd -> emitI "fdiv.s" [build rd, build lhs, build rhs]
  Feq lhs rhs -> for_ (xreg rdM) \rd -> emitI "feq.s" [build rd, build lhs, build rhs]
  Flt lhs rhs -> for_ (xreg rdM) \rd -> emitI "flt.s" [build rd, build lhs, build rhs]
  Fle lhs rhs -> for_ (xreg rdM) \rd -> emitI "fle.s" [build rd, build lhs, build rhs]
  FSqrt rs -> for_ (freg rdM) \rd -> emitI "fsqrt.s" [build rd, build rs]
  FAbs rs -> for_ (freg rdM) \rd -> emitI "fabs.s" [build rd, build rs]
  FLw offset addr -> for_ (freg rdM) \rd -> emitI "flw" [build rd, memFormat offset addr]
  FloatOfInt rs -> for_ (freg rdM) \rd -> emitI "fcvt.s.w" [build rd, build rs]
  IntOfFloat rs -> for_ (xreg rdM) \rd -> emitI "fcvt.w.s" [build rd, build rs]
  FloatOfBits rs -> for_ (freg rdM) \rd -> emitI "fmv.w.x" [build rd, build rs]
  BitsOfFloat rs -> for_ (xreg rdM) \rd -> emitI "fmv.x.w" [build rd, build rs]
  In base -> emitI "lw" [build (fromMaybe Zero (xreg rdM)), memFormat 4 base]
  Out base rs -> emitI "sw" [build rs, memFormat 0 base]
  Alloc size -> do
    emitI "addi" [build regHp, build regHp, BB.intDec size]
    for_ (xreg rdM) \rd -> emitI "addi" [build rd, build regHp, BB.intDec (-size)]
  AllocDyn rs -> do
    emitI "add" [build regHp, build regHp, build rs]
    for_ (xreg rdM) \rd -> emitI "sub" [build rd, build regHp, build rs]
  where
    xreg :: Maybe (Operand GPR XReg FReg) -> Maybe XReg
    xreg = fmap \(OpX r) -> r
    freg :: Maybe (Operand FPR XReg FReg) -> Maybe FReg
    freg = fmap \(OpF r) -> r

emitStmt :: (Writer BB.Builder :> es) => Stmt XReg FReg -> Eff es ()
emitStmt = \case
  Let dst inst -> emitInst dst inst
  Spill (SpillSlot i) reg -> case reg of
    OpX rs -> emitI "sw" [build rs, memFormat (i * 4) Sp]
    OpF fs -> emitI "fsw" [build fs, memFormat (i * 4) Sp]
  Reload reg (SpillSlot i) -> case reg of
    OpX rd -> emitI "lw" [build rd, memFormat (i * 4) Sp]
    OpF fd -> emitI "flw" [build fd, memFormat (i * 4) Sp]

emitTerm :: (Writer BB.Builder :> es, Reader Frame :> es) => Terminator r XReg FReg -> Eff es ()
emitTerm = \case
  Jump j _ _ -> emitI "j" [build (blockLabel j)]
  Br rel lhs rhs thn _ -> emitI b [build lhs, build rhs, build (blockLabel thn)]
    where
      b = case rel of
        Eq -> "beq"
        Neq -> "bne"
        Lt -> "blt"
        Le -> "ble"
        Gt -> "bgt"
        Ge -> "bge"
  (Ret {}; RetUnit) -> do
    size <- asks @Frame (.size)
    emitI "lw" [build Ra, memFormat (size - 4) Sp]
    emitI "addi" [build Sp, build Sp, BB.intDec size]
    emitI "ret" []
  TailCall (Direct label) _ _ -> emitI "call" [build label]
  TailCall (Indirect code) _ _ -> emitI "jalr" [build code]
  Halt -> emitI "ebreak" []

emitBlock :: (Writer BB.Builder :> es, Reader Frame :> es) => BlockId -> Block c XReg FReg -> Eff es ()
emitBlock bid Block {body, term} = do
  emitL (blockLabel bid)
  traverse_ emitStmt body
  emitTerm term

emitFun :: (Writer BB.Builder :> es) => FunDef XReg FReg -> Eff es ()
emitFun FunDef {label, entry, blocks} = do
  let frame = frameOf blocks
      rpo = revPostOrdering entry blocks
  emitL label
  emitI "addi" [build Sp, build Sp, "-" <> BB.intDec frame.size]
  emitI "sw" [build Ra, memFormat (frame.size - 4) Sp]
  runReader frame $ traverse_ (uncurry emitBlock) [(bid, blocks M.! bid) | bid <- rpo]

emit :: Program XReg FReg -> Eff es BB.Builder
emit (Program heapBase fundefs main) = execWriter do
  tell @BB.Builder ".section\t.text\n"
  tell @BB.Builder ".global\thamal_start\n"
  emitI "li" [build Sp, BB.intDec 0x0800_0000]
  emitI "li" [build regHp, BB.intDec heapBase]
  emitFun main
  mapM_ emitFun fundefs
  -- runtime(hamal_fill)
  emitL $ Global "hamal_fill" -- a0 = addr, a1 = n, a2 = bits
  emitI "slli" [build A1, build A1, BB.intDec 2]
  emitI "add" [build A1, build A1, build A0]
  emitI "bge" [build A0, build A1, "hamal_fill.end"]
  emitL $ Global "hamal_fill.loop"
  emitI "sw" [build A2, memFormat 0 A0]
  emitI "addi" [build A0, build A0, BB.intDec 4]
  emitI "blt" [build A0, build A1, "hamal_fill.loop"]
  emitL $ Global "hamal_fill.end"
  emitI "ret" []
