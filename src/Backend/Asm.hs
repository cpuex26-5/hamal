{-# LANGUAGE TemplateHaskell #-}

module Backend.Asm (RegClass (..), SingClass (..), SomeClass (..), KnownClass (..), BlockId (..), Block (..), Callee (..), Slot (..), Stmt (..), Terminator (..), Operand (..), Inst (..), FunDef (..), Program (..), XReg (..), FReg (..), expect, unwrapOp, operands, traverseFunDefs, mapFunDefs, traverseBlocks, mapBlocks) where

import Basic (Rel)
import Buildable (Buildable (..))
import Data.Bifoldable (Bifoldable (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Bifunctor.TH (deriveBifoldable, deriveBifunctor, deriveBitraversable)
import Data.Bitraversable (Bitraversable (..))
import Data.ByteString.Builder (string7)
import Data.Char (toLower)
import Data.Functor.Identity (Identity (runIdentity))
import Data.Int (Int32)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Type.Equality (TestEquality (..), (:~:) (..))
import Imm (SImm, UImm)
import Name (Id, Label)
import Pretty qualified as P
import Prettyprinter (Doc, Pretty (..), align, brackets, nest, tupled, (<+>))

data RegClass = GPR | FPR | Void

data SingClass (c :: RegClass) where
  SGPR :: SingClass GPR
  SFPR :: SingClass FPR
  SVoid :: SingClass Void

class KnownClass (c :: RegClass) where
  singClass :: SingClass c

instance KnownClass GPR where singClass = SGPR

instance KnownClass FPR where singClass = SFPR

instance KnownClass Void where singClass = SVoid

data SomeClass where
  SomeClass :: (KnownClass c) => SingClass c -> SomeClass

instance TestEquality SingClass where
  testEquality SGPR SGPR = Just Refl
  testEquality SFPR SFPR = Just Refl
  testEquality SVoid SVoid = Just Refl
  testEquality _ _ = Nothing

expect :: SingClass a -> SingClass b -> a :~: b
expect a b = fromMaybe (error $ "unreachable(expect): class mismatch " <> show (a, b)) (testEquality a b)

newtype BlockId = BlockId Id
  deriving newtype (Eq, Ord, Show)

data Block (r :: RegClass) x f = Block
  { xparams :: [x]
  , fparams :: [f]
  , body :: [Stmt x f]
  , term :: Terminator r x f
  }
  deriving stock (Show)

data Operand (c :: RegClass) x f where
  Gpr :: x -> Operand GPR x f
  Fpr :: f -> Operand FPR x f

deriving stock instance (Eq x, Eq f) => Eq (Operand c x f)

unwrapOp :: Operand c a a -> a
unwrapOp = \case
  Gpr x -> x
  Fpr f -> f

operands :: (Bifoldable bf) => bf x f -> ([x], [f])
operands = bifoldMap (\x -> ([x], [])) (\f -> ([], [f]))

newtype Slot
  = SpillSlot Id
  -- \| Incoming Int
  -- \| Outgoing Int
  deriving stock (Show)

data Stmt x f where
  Let :: Maybe (Operand c x f) -> Inst c x f -> Stmt x f

data Callee x = Direct Label | Indirect x
  deriving stock (Show, Functor, Foldable, Traversable)

data Terminator (r :: RegClass) x f where
  Jump :: BlockId -> [x] -> [f] -> Terminator r x f
  Br :: Rel -> Operand c x f -> Operand c x f -> BlockId -> BlockId -> Terminator r x f
  Ret :: Operand r x f -> Terminator r x f
  RetUnit :: Terminator Void x f
  Halt :: Terminator Void x f

data Inst (c :: RegClass) x f where
  -- Common
  Mv :: Operand c x f -> Inst c x f
  Store :: Operand c x f -> SImm 12 -> x -> Inst Void x f
  Call :: Callee x -> [x] -> [f] -> Inst c x f
  Spill :: Slot -> Operand c x f -> Inst Void x f
  Reload :: Slot -> Inst c x f
  Alloc :: UImm 11 -> Inst GPR x f
  AllocDyn :: x -> Inst GPR x f
  -- GPR
  Li :: Int32 -> Inst GPR x f
  La :: Label -> Inst GPR x f
  Lw :: SImm 12 -> x -> Inst GPR x f
  Xor :: x -> x -> Inst GPR x f
  Xori :: x -> SImm 12 -> Inst GPR x f
  Neg :: x -> Inst GPR x f
  Add :: x -> x -> Inst GPR x f
  Addi :: x -> SImm 12 -> Inst GPR x f
  Sub :: x -> x -> Inst GPR x f
  Slli :: x -> UImm 5 -> Inst GPR x f
  Srai :: x -> UImm 5 -> Inst GPR x f
  Slt :: x -> x -> Inst GPR x f
  Seqz :: x -> Inst GPR x f
  Snez :: x -> Inst GPR x f
  In :: x -> Inst GPR x f
  Out :: x -> x -> Inst Void x f
  -- FPR
  FLi :: Float -> Inst FPR x f
  FLw :: SImm 12 -> x -> Inst FPR x f
  FAdd :: f -> f -> Inst FPR x f
  FNeg :: f -> Inst FPR x f
  FSub :: f -> f -> Inst FPR x f
  FMul :: f -> f -> Inst FPR x f
  FDiv :: f -> f -> Inst FPR x f
  Feq :: f -> f -> Inst GPR x f
  Flt :: f -> f -> Inst GPR x f
  Fle :: f -> f -> Inst GPR x f
  FSqrt :: f -> Inst FPR x f
  FAbs :: f -> Inst FPR x f
  Floor :: f -> Inst FPR x f
  FloatOfInt :: x -> Inst FPR x f
  IntOfFloat :: f -> Inst GPR x f
  FloatOfBits :: x -> Inst FPR x f
  BitsOfFloat :: f -> Inst GPR x f

data FunDef x f where
  FunDef ::
    { label :: Label
    , ret :: SingClass c
    , entry :: BlockId
    , blocks :: M.Map BlockId (Block c x f)
    } ->
    FunDef x f

data Program x f = Program
  { heapBase :: Int32
  , fundefs :: [FunDef x f]
  , main :: FunDef x f
  }
  deriving stock (Show)

traverseFunDefs :: (Applicative m) => (FunDef x f -> m (FunDef x' f')) -> Program x f -> m (Program x' f')
traverseFunDefs f Program {heapBase, fundefs, main} = Program heapBase <$> traverse f fundefs <*> f main

mapFunDefs :: (FunDef x f -> FunDef x' f') -> Program x f -> Program x' f'
mapFunDefs f = runIdentity . traverseFunDefs (pure . f)

traverseBlocks :: (Applicative m) => (forall r. Block r x f -> m (Block r x' f')) -> FunDef x f -> m (FunDef x' f')
traverseBlocks f FunDef {label, ret, entry, blocks} = FunDef label ret entry <$> traverse f blocks

mapBlocks :: (forall r. Block r x f -> Block r x' f') -> FunDef x f -> FunDef x' f'
mapBlocks f = runIdentity . traverseBlocks (pure . f)

data XReg
  = Zero
  | Ra
  | Sp
  | Gp
  | Tp
  | T0
  | T1
  | T2
  | S0
  | S1
  | A0
  | A1
  | A2
  | A3
  | A4
  | A5
  | A6
  | A7
  | S2
  | S3
  | S4
  | S5
  | S6
  | S7
  | S8
  | S9
  | S10
  | S11
  | T3
  | T4
  | T5
  | T6
  deriving stock (Show, Eq, Ord, Enum)

data FReg
  = Ft0
  | Ft1
  | Ft2
  | Ft3
  | Ft4
  | Ft5
  | Ft6
  | Ft7
  | Fs0
  | Fs1
  | Fa0
  | Fa1
  | Fa2
  | Fa3
  | Fa4
  | Fa5
  | Fa6
  | Fa7
  | Fs2
  | Fs3
  | Fs4
  | Fs5
  | Fs6
  | Fs7
  | Fs8
  | Fs9
  | Fs10
  | Fs11
  | Ft8
  | Ft9
  | Ft10
  | Ft11
  deriving stock (Show, Eq, Ord, Enum)

deriving stock instance Show (SingClass c)

deriving stock instance (Show x, Show f) => Show (Operand c x f)

deriving stock instance (Show x, Show f) => Show (Stmt x f)

deriving stock instance (Show x, Show f) => Show (Terminator c x f)

deriving stock instance (Show x, Show f) => Show (FunDef x f)

deriving stock instance (Show x, Show f) => Show (Inst c x f)

instance Pretty (SingClass c) where
  pretty = \case
    SGPR -> "gpr"
    SFPR -> "fpr"
    SVoid -> "void"

instance (Pretty x, Pretty f) => Pretty (Operand c x f) where
  pretty (Gpr x) = pretty x
  pretty (Fpr f) = pretty f

instance Pretty BlockId where
  pretty (BlockId ident) = P.target ident

prettyBlock :: (Pretty x, Pretty f) => BlockId -> Block c x f -> Doc ann
prettyBlock label Block {xparams, fparams, body, term} =
  nest 2 . P.stacked $ (withArgs label xparams fparams <> ":") : (pretty <$> body) <> [pretty term]

instance (Pretty x) => Pretty (Callee x) where
  pretty = \case
    Direct label -> pretty label
    Indirect code -> pretty code

instance Pretty Slot where
  pretty = \case
    SpillSlot n -> brackets ("spill" <+> pretty n)

-- Incoming n -> brackets ("in" <+> pretty n)
-- Outgoing n -> brackets ("out" <+> pretty n)

instance (Pretty x, Pretty f) => Pretty (Stmt x f) where
  pretty = \case
    Let Nothing inst -> pretty inst
    Let (Just dst) inst -> pretty dst <+> "<-" <+> align (pretty inst)

instance (Pretty x, Pretty f) => Pretty (Terminator c x f) where
  pretty = \case
    Jump target xargs fargs -> "jump" <+> withArgs target xargs fargs
    Br rel lhs rhs thn els -> P.insn "br" [pretty lhs <+> pretty rel <+> pretty rhs, pretty thn, pretty els]
    Ret src -> "ret" <+> pretty src
    RetUnit -> "ret"
    Halt -> "halt"

withArgs :: (Pretty x, Pretty f) => BlockId -> [x] -> [f] -> Doc ann
withArgs target xargs fargs = pretty target <+> tupled (pretty <$> xargs) <+> tupled (pretty <$> fargs)

instance (Pretty x, Pretty f) => Pretty (FunDef x f) where
  pretty FunDef {label, ret, entry, blocks} =
    nest 2 . P.stacked $ header : (uncurry prettyBlock <$> entryFirst)
    where
      header =
        "fundef"
          <+> pretty label
          <+> "->"
          <+> pretty ret
          <+> "="
      entryFirst =
        maybe id (\b -> ((entry, b) :)) (M.lookup entry blocks) (M.toList (M.delete entry blocks))

instance (Pretty x, Pretty f) => Pretty (Inst c x f) where
  pretty = \case
    Mv rs -> P.insn "mv" [pretty rs]
    Store rs offset base -> P.insn "store" [pretty rs, P.mem offset base]
    Call callee xargs fargs -> P.call "call" (pretty callee) xargs fargs
    Spill slot src -> pretty slot <+> "<-" <+> pretty src
    Reload slot -> pretty slot
    Alloc size -> P.insn "alloc" [pretty size]
    AllocDyn size -> P.insn "allocdyn" [pretty size]
    In base -> P.insn "in" [pretty base]
    Out base rs -> P.insn "out" [pretty base, pretty rs]
    Li imm -> P.insn "li" [pretty imm]
    La label -> P.insn "la" [pretty label]
    Lw offset base -> P.insn "lw" [P.mem offset base]
    Neg rs -> P.insn "neg" [pretty rs]
    Add rs1 rs2 -> P.insn "add" [pretty rs1, pretty rs2]
    Addi rs imm -> P.insn "addi" [pretty rs, pretty imm]
    Xor rs1 rs2 -> P.insn "xor" [pretty rs1, pretty rs2]
    Xori rs imm -> P.insn "xori" [pretty rs, pretty imm]
    Sub rs1 rs2 -> P.insn "sub" [pretty rs1, pretty rs2]
    Slli rs imm -> P.insn "slli" [pretty rs, pretty imm]
    Srai rs imm -> P.insn "srai" [pretty rs, pretty imm]
    Slt rs1 rs2 -> P.insn "slt" [pretty rs1, pretty rs2]
    Seqz rs -> P.insn "seqz" [pretty rs]
    Snez rs -> P.insn "snez" [pretty rs]
    FLi imm -> P.insn "fli" [pretty imm]
    FLw offset base -> P.insn "flw" [P.mem offset base]
    FAdd rs1 rs2 -> P.insn "fadd" [pretty rs1, pretty rs2]
    FNeg rs -> P.insn "fneg" [pretty rs]
    FSub rs1 rs2 -> P.insn "fsub" [pretty rs1, pretty rs2]
    FMul rs1 rs2 -> P.insn "fmul" [pretty rs1, pretty rs2]
    FDiv rs1 rs2 -> P.insn "fdiv" [pretty rs1, pretty rs2]
    Feq rs1 rs2 -> P.insn "feq" [pretty rs1, pretty rs2]
    Flt rs1 rs2 -> P.insn "flt" [pretty rs1, pretty rs2]
    Fle rs1 rs2 -> P.insn "fle" [pretty rs1, pretty rs2]
    FSqrt rs -> P.insn "fsqrt" [pretty rs]
    FAbs rs -> P.insn "fabs" [pretty rs]
    Floor rs -> P.insn "floor" [pretty rs]
    FloatOfInt rs -> P.insn "float_of_int" [pretty rs]
    IntOfFloat rs -> P.insn "int_of_float" [pretty rs]
    FloatOfBits rs -> P.insn "float_of_bits" [pretty rs]
    BitsOfFloat rs -> P.insn "bits_of_float" [pretty rs]

instance (Pretty x, Pretty f) => Pretty (Program x f) where
  pretty (Program _ fundefs main) = P.paragraphs (pretty <$> fundefs <> [main])

instance Buildable XReg where
  build = string7 . fmap toLower . show

instance Buildable FReg where
  build = string7 . fmap toLower . show

instance Pretty XReg where
  pretty = pretty . fmap toLower . show

instance Pretty FReg where
  pretty = pretty . fmap toLower . show

instance (Buildable x, Buildable f) => Buildable (Operand c x f) where
  build = \case
    Gpr x -> build x
    Fpr f -> build f

deriving stock instance Functor (Operand c x)

deriveBifunctor ''Operand
deriveBifoldable ''Operand
deriveBitraversable ''Operand

deriving stock instance Functor (Terminator c x)

deriveBifunctor ''Terminator
deriveBifoldable ''Terminator
deriveBitraversable ''Terminator

deriving stock instance Functor (Inst c x)

deriveBifunctor ''Inst
deriveBifoldable ''Inst
deriveBitraversable ''Inst

deriving stock instance Functor (Stmt x)

deriveBifoldable ''Stmt
deriveBifunctor ''Stmt
deriveBitraversable ''Stmt

deriving stock instance Functor (Block c x)

deriveBifoldable ''Block
deriveBifunctor ''Block
deriveBitraversable ''Block

deriving stock instance Functor (FunDef x)

instance Bifunctor FunDef where
  bimap f g (FunDef label ret entry blocks) = FunDef label ret entry (bimap f g <$> blocks)

instance Bifoldable FunDef where
  bifoldMap f g FunDef {blocks} = foldMap (bifoldMap f g) blocks

instance Bitraversable FunDef where
  bitraverse f g (FunDef label ret entry blocks) = FunDef label ret entry <$> traverse (bitraverse f g) blocks

deriving stock instance Functor (Program x)

deriveBifoldable ''Program
deriveBifunctor ''Program
deriveBitraversable ''Program
