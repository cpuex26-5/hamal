module Backend.Emit (emit) where

import Backend.Asm (Block (..), BlockId (..), Callee (..), FReg (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), Terminator (..), XReg (..))
import Backend.Cfg (reversePostOrder)
import Basic (Rel (..), negateRel)
import Buildable (Buildable (build))
import Control.Monad (unless)
import Data.Bits (shiftR, (.&.))
import Data.Bool (bool)
import Data.ByteString.Builder qualified as BB
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, traverse_)
import Data.List (intersperse)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, ask, asks, runReader)
import Effectful.Writer.Static.Local (Writer, execWriter, tell)
import GHC.Float (castFloatToWord32)
import Imm (SImm (..), UImm (..))
import Name (Id, Label (..))

blockLabel :: BlockId -> Label
blockLabel (BlockId bid) = Local bid

data Frame = Frame
  { size :: Int
  , offsets :: M.Map Id Int
  , isLeaf :: Bool
  }
  deriving stock (Show)

regHp :: XReg
regHp = Gp

emit :: Program XReg FReg -> Eff es BB.Builder
emit (Program heapBase fundefs main) = execWriter do
  emitI "li" [build Sp, BB.intDec 0x0800_0000]
  emitI "li" [build regHp, BB.int32Dec heapBase]
  emitFun main
  mapM_ emitFun fundefs

  emitL $ Global "hamal_fill" -- a0 = addr, a1 = n, a2 = bits
  emitI "slli" [build A1, build A1, BB.intDec 2]
  emitI "add" [build A1, build A1, build A0]
  emitI "bge" [build A0, build A1, "hamal_fill_end"]
  emitL $ Global "hamal_fill_loop"
  emitI "sw" [build A2, memFormat 0 A0]
  emitI "addi" [build A0, build A0, BB.intDec 4]
  emitI "blt" [build A0, build A1, "hamal_fill_loop"]
  emitL $ Global "hamal_fill_end"
  emitI "ret" []

emitFun :: (Writer BB.Builder :> es) => FunDef XReg FReg -> Eff es ()
emitFun FunDef {label, entry, blocks} = do
  let frame = frameOf blocks
      rpo = reversePostOrder entry blocks
      nexts = case rpo of
        [] -> []
        _ : tl -> (Just <$> tl) <> [Nothing]
  emitL label
  unless (frame.size == 0) $ emitI "addi" [build Sp, build Sp, "-" <> BB.intDec frame.size]
  unless frame.isLeaf $ emitI "sw" [build Ra, memFormat (frame.size - 4) Sp]
  runReader frame $
    traverse_
      (\(next, bid, block) -> emitBlock next bid block)
      [(next, bid, blocks M.! bid) | (bid, next) <- zip rpo nexts]

emitBlock :: (Writer BB.Builder :> es, Reader Frame :> es) => Maybe BlockId -> BlockId -> Block c XReg FReg -> Eff es ()
emitBlock fallThrough bid Block {body, term} = do
  emitL (blockLabel bid)
  traverse_ emitStmt body
  emitTerm fallThrough term

emitStmt :: (Writer BB.Builder :> es, Reader Frame :> es) => Stmt XReg FReg -> Eff es ()
emitStmt = \case
  Let (Just (Gpr Zero)) _ -> pure ()
  Let dst inst -> emitInst dst inst

emitTerm :: (Writer BB.Builder :> es, Reader Frame :> es) => Maybe BlockId -> Terminator r XReg FReg -> Eff es ()
emitTerm next = \case
  Jump join _ _
    | Just join == next -> pure ()
    | otherwise -> emitI "j" [build (blockLabel join)]
  Br rel lhs rhs thn els
    | next == Just thn -> do
        emitI (prefix <> suffix (negateRel rel)) [build lhs, build rhs, build (blockLabel els)]
    | otherwise -> do
        emitI (prefix <> suffix rel) [build lhs, build rhs, build (blockLabel thn)]
        unless (next == Just els) $ emitI "j" [build (blockLabel els)]
    where
      prefix = case lhs of
        Gpr _ -> "b"
        Fpr _ -> "fb"
      suffix = \case
        Eq -> "eq"
        Neq -> "ne"
        Lt -> "lt"
        Le -> "le"
        Gt -> "gt"
        Ge -> "ge"
  (Ret {}; RetUnit) -> do
    Frame {size, isLeaf} <- ask @Frame
    unless isLeaf $ emitI "lw" [build Ra, memFormat (size - 4) Sp]
    unless (size == 0) $ emitI "addi" [build Sp, build Sp, BB.intDec size]
    emitI "ret" []
  TailCall (Direct label) _ _ -> emitI "call" [build label]
  TailCall (Indirect code) _ _ -> emitI "jalr" [build Ra, memFormat 0 code]
  Halt -> emitI "ebreak" []

frameOf :: M.Map BlockId (Block c XReg FReg) -> Frame
frameOf blocks = Frame (length slots * 4 + bool 4 0 isLeaf) offsets isLeaf
  where
    slots =
      nubOrd
        [ slot
        | (_, Block {body}) <- M.toList blocks
        , Let _ (Spill (SpillSlot slot) _) <- body
        ]
    offsets = M.fromList (slots `zip` [0, 4 ..])
    isLeaf = null $ [() | (_, Block {body}) <- M.toList blocks, Let _ (Call {}) <- body] <> [() | (_, Block {term = TailCall {}}) <- M.toList blocks]

emitI :: (Writer BB.Builder :> es) => BB.Builder -> [BB.Builder] -> Eff es ()
emitI op args = tell $ "\t" <> op <> "\t" <> mconcat (intersperse ", " args) <> "\n"

emitL :: (Writer BB.Builder :> es) => Label -> Eff es ()
emitL label = tell $ build label <> ":\n"

memFormat :: (Buildable a) => Int -> a -> BB.Builder
memFormat offset base = BB.intDec offset <> "(" <> build base <> ")"

emitInst :: (Writer BB.Builder :> es, Reader Frame :> es) => Maybe (Operand c XReg FReg) -> Inst c XReg FReg -> Eff es ()
emitInst rdM = \case
  Li imm -> for_ rdM \rd -> emitI "li" [build rd, BB.int32Dec imm]
  La label -> for_ rdM \rd -> emitI "la" [build rd, build label]
  Mv rs -> case rs of
    Gpr x -> for_ rdM \rd -> unless (rs == rd) $ emitI "mv" [build rd, build x]
    Fpr f -> for_ rdM \rd -> unless (rs == rd) $ emitI "fmv.s" [build rd, build f]
  Neg rs -> for_ rdM \rd -> emitI "sub" [build rd, build Zero, build rs]
  Add rs1 rs2 -> for_ rdM \rd -> emitI "add" [build rd, build rs1, build rs2]
  Addi rs1 imm -> for_ rdM \rd -> emitI "addi" [build rd, build rs1, build imm]
  Xor rs1 rs2 -> for_ rdM \rd -> emitI "xor" [build rd, build rs1, build rs2]
  Xori rs1 imm -> for_ rdM \rd -> emitI "xori" [build rd, build rs1, build imm]
  Sub rs1 rs2 -> for_ rdM \rd -> emitI "sub" [build rd, build rs1, build rs2]
  Slli rs imm -> for_ rdM \rd -> emitI "slli" [build rd, build rs, build imm]
  Srai rs imm -> for_ rdM \rd -> emitI "srai" [build rd, build rs, build imm]
  Slt rs1 rs2 -> for_ rdM \rd -> emitI "slt" [build rd, build rs1, build rs2]
  Seqz rs -> for_ rdM \rd -> emitI "sltiu" [build rd, build rs, BB.intDec 1]
  Snez rs -> for_ rdM \rd -> emitI "sltu" [build rd, build Zero, build rs]
  Lw (SImm offset) rs -> for_ rdM \rd -> emitI "lw" [build rd, memFormat (fromIntegral offset) rs]
  Store rs (SImm offset) addr -> case rs of
    Gpr x -> emitI "sw" [build x, memFormat (fromIntegral offset) addr]
    Fpr f -> emitI "fsw" [build f, memFormat (fromIntegral offset) addr]
  Call (Direct label) _ _ -> emitI "call" [build label]
  Call (Indirect code) _ _ -> emitI "jalr" [build Ra, memFormat 0 code]
  FLi imm -> for_ rdM \rd -> do
    let flhi = castFloatToWord32 imm .&. 0x00000FFF
        flui = castFloatToWord32 imm `shiftR` 12
    emitI "flui" [build rd, BB.intDec (fromIntegral flui)]
    unless (flhi == 0) $ emitI "flhi" [build rd, build rd, BB.intDec (fromIntegral flhi)]
  FLw (SImm offset) addr -> for_ rdM \rd -> emitI "flw" [build rd, memFormat (fromIntegral offset) addr]
  FNeg rs -> for_ rdM \rd -> emitI "fneg.s" [build rd, build rs]
  FAdd lhs rhs -> for_ rdM \rd -> emitI "fadd.s" [build rd, build lhs, build rhs]
  FSub lhs rhs -> for_ rdM \rd -> emitI "fsub.s" [build rd, build lhs, build rhs]
  FMul lhs rhs -> for_ rdM \rd -> emitI "fmul.s" [build rd, build lhs, build rhs]
  FDiv lhs rhs -> for_ rdM \rd -> emitI "fdiv.s" [build rd, build lhs, build rhs]
  Feq lhs rhs -> for_ rdM \rd -> emitI "feq.s" [build rd, build lhs, build rhs]
  Flt lhs rhs -> for_ rdM \rd -> emitI "flt.s" [build rd, build lhs, build rhs]
  Fle lhs rhs -> for_ rdM \rd -> emitI "fle.s" [build rd, build lhs, build rhs]
  FSqrt rs -> for_ rdM \rd -> emitI "fsqrt.s" [build rd, build rs]
  FAbs rs -> for_ rdM \rd -> emitI "fabs.s" [build rd, build rs]
  Floor rs -> for_ rdM \rd -> emitI "floor" [build rd, build rs]
  FloatOfInt rs -> for_ rdM \rd -> emitI "fcvt.s.w" [build rd, build rs]
  IntOfFloat rs -> for_ rdM \rd -> emitI "fcvt.w.s" [build rd, build rs]
  FloatOfBits rs -> for_ rdM \rd -> emitI "fmv.w.x" [build rd, build rs]
  BitsOfFloat rs -> for_ rdM \rd -> emitI "fmv.x.w" [build rd, build rs]
  In base -> emitI "lw" [build (fromMaybe (Gpr Zero) rdM), memFormat 4 base]
  Out base rs -> emitI "sw" [build rs, memFormat 0 base]
  Alloc (UImm size) -> do
    emitI "addi" [build regHp, build regHp, BB.int32Dec size]
    for_ rdM \rd -> emitI "addi" [build rd, build regHp, BB.int32Dec (-size)]
  AllocDyn rs -> do
    emitI "add" [build regHp, build regHp, build rs]
    for_ rdM \rd -> emitI "sub" [build rd, build regHp, build rs]
  Spill (SpillSlot spill) reg -> do
    offset <- asks @Frame (\frame -> frame.offsets M.! spill)
    case reg of
      Gpr rs -> emitI "sw" [build rs, memFormat offset Sp]
      Fpr fs -> emitI "fsw" [build fs, memFormat offset Sp]
  Reload (SpillSlot spill) -> for_ rdM \reg -> do
    offset <- asks @Frame (\frame -> frame.offsets M.! spill)
    case reg of
      Gpr rd -> emitI "lw" [build rd, memFormat offset Sp]
      Fpr fd -> emitI "flw" [build fd, memFormat offset Sp]
