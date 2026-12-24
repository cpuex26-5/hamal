module Backend.Opt.Combine (combine) where

import Affine (Affine (..), constant, scale, var)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program, RegClass (..), Stmt (..), traverseFunDefs)
import Backend.Cfg (reversePostOrder)
import Data.Bifunctor (first)
import Data.Bits (countTrailingZeros, shiftR, xor, (.&.))
import Data.Bool (bool)
import Data.Foldable (traverse_)
import Data.Group (invert, (~~))
import Data.Int (Int32)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, get, modify)
import Imm (SImm (..), UImm (..), simm, uimm)
import Name (Fresh, Id, fresh)

traverseBlocksWithRPO :: (Applicative m) => (forall r. Block r x f -> m (Block r x' f')) -> FunDef x f -> m (FunDef x' f')
traverseBlocksWithRPO f FunDef {label, ret, entry, blocks} =
  FunDef label ret entry . M.fromList <$> traverse (\bid -> (bid,) <$> f (blocks M.! bid)) (reversePostOrder entry blocks)

data Simple = Constant Int32 | Offset Id Int32

affine :: Simple -> Affine
affine = \case
  Constant n -> constant n
  Offset x n -> var x <> constant n

simple :: Affine -> Maybe Simple
simple = \case
  Affine [] c -> Just (Constant c)
  Affine [(base, 1)] c -> Just (Offset base c)
  _ -> Nothing

type Env = M.Map Id Simple

combine :: (Fresh :> es) => Program Id Id -> Eff es (Program Id Id)
combine =
  traverseFunDefs $
    evalState @Env M.empty
      . traverseBlocksWithRPO (\block -> do body <- concat <$> traverse combineStmt block.body; pure block {body})

combineStmt :: (State Env :> es, Fresh :> es) => Stmt Id Id -> Eff es [Stmt Id Id]
combineStmt (Let dst inst) = do
  env <- get
  case inst of
    _
      | Just (Gpr d) <- dst
      , Just aff <- eval (first (lookupSimple env) inst) -> do
          traverse_ (modify . M.insert d) (simple aff)
          pure [Let dst $ fromMaybe inst (materialize aff)]
    Store src offset base -> foldOffset env offset base (Store src)
    Lw offset base -> foldOffset env offset base Lw
    FLw offset base -> foldOffset env offset base FLw
    _ -> pure [Let dst inst]
  where
    lookupSimple env x = M.findWithDefault (Offset x 0) x env
    foldOffset env (SImm offset) base constr = case lookupSimple env base of
      Constant n | Just imm <- simm (offset + n) -> do
        zero <- fresh "zero"
        pure [Let (Just (Gpr zero)) (Li 0), Let dst (constr imm zero)]
      Offset base' n | Just imm <- simm (offset + n) -> pure [Let dst (constr imm base')]
      _ -> pure [Let dst inst]

eval :: Inst GPR Simple f -> Maybe Affine
eval = \case
  Mv (Gpr s) -> Just (affine s)
  Li n -> Just (constant n)
  Addi s (SImm imm) -> Just (affine s <> constant imm)
  Add s t -> Just (affine s <> affine t)
  Sub s t -> Just (affine s ~~ affine t)
  Neg s -> Just (invert (affine s))
  Slli s (UImm shamt) -> Just (scale (2 ^ shamt) (affine s))
  Xor (Constant n) (Constant m) -> Just (constant (n `xor` m))
  Xori (Constant n) (SImm imm) -> Just (constant (n `xor` imm))
  Srai (Constant n) (UImm shamt) -> Just (constant (n `shiftR` fromIntegral shamt))
  Slt (Constant n) (Constant m) -> Just (constant (bool 0 1 (n < m)))
  Seqz (Constant n) -> Just (constant (bool 0 1 (n == 0)))
  Snez (Constant n) -> Just (constant (bool 0 1 (n /= 0)))
  _ -> Nothing

materialize :: Affine -> Maybe (Inst GPR Id Id)
materialize = \case
  Affine [] c -> pure $ Li c
  Affine [(x, 1)] 0 -> pure $ Mv (Gpr x)
  Affine [(x, 1)] (simm -> Just imm) -> pure $ Addi x imm
  Affine [(x, 1), (y, 1)] 0 -> pure $ Add x y
  Affine [(x, 1), (y, -1)] 0 -> pure $ Sub x y
  Affine [(x, -1)] 0 -> pure $ Neg x
  Affine [(x, log2 -> Just shamt)] 0 -> pure $ Slli x shamt
  _ -> Nothing
  where
    log2 n
      | n > 0, n .&. (n - 1) == 0 = uimm (countTrailingZeros n)
      | otherwise = Nothing
