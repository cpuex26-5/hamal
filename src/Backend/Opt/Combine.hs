module Backend.Opt.Combine (combine) where

import Affine (Affine (..), atom, cAtom, scale)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program, RegClass (..), Stmt (..), traverseFunDefs)
import Backend.Cfg (reversePostOrder)
import Data.Bifunctor (first)
import Data.Bits (countTrailingZeros, shiftR, xor, (.&.))
import Data.Foldable (traverse_)
import Data.Group (invert, (~~))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, get, modify)
import Name (Fresh, Id, fresh)

traverseBlocksWithRPO :: (Monad m) => (forall r. Block r x f -> m (Block r x' f')) -> FunDef x f -> m (FunDef x' f')
traverseBlocksWithRPO f FunDef {label, ret, entry, blocks} =
  FunDef label ret entry . M.fromList <$> traverse (\bid -> (bid,) <$> f (blocks M.! bid)) (reversePostOrder entry blocks)

data Simple = Constant Int | Offset Id Int

affine :: Simple -> Affine
affine = \case
  Constant n -> cAtom n
  Offset x n -> atom x <> cAtom n

simple :: Affine -> Maybe Simple
simple (Affine terms constant)
  | M.null terms = Just (Constant constant)
  | [(base, 1)] <- M.toList terms = Just (Offset base constant)
  | otherwise = Nothing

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
    foldOffset env offset base constr = case lookupSimple env base of
      Constant n -> do
        zero <- fresh "zero"
        pure [Let (Just (Gpr zero)) (Li 0), Let dst (constr (offset + n) zero)]
      Offset base' n -> pure [Let dst (constr (offset + n) base')]

eval :: Inst GPR Simple f -> Maybe Affine
eval = \case
  Mv (Gpr s) -> Just (affine s)
  Li n -> Just (cAtom n)
  Addi s n -> Just (affine s <> cAtom n)
  Add s t -> Just (affine s <> affine t)
  Sub s t -> Just (affine s ~~ affine t)
  Neg s -> Just (invert (affine s))
  Slli s shamt -> Just (scale (2 ^ shamt) (affine s))
  Xor (Constant n) (Constant m) -> Just (cAtom (n `xor` m))
  Xori (Constant n) imm -> Just (cAtom (n `xor` imm))
  Srai (Constant n) shamt -> Just (cAtom (n `shiftR` shamt))
  Slt (Constant n) (Constant m) -> Just (cAtom (fromEnum (n < m)))
  Seqz (Constant n) -> Just (cAtom (fromEnum (n == 0)))
  Snez (Constant n) -> Just (cAtom (fromEnum (n /= 0)))
  _ -> Nothing

materialize :: Affine -> Maybe (Inst GPR Id Id)
materialize = \case
  Affine terms constant | M.null terms -> pure $ Li constant
  Affine (M.toList -> [(x, 1)]) 0 -> pure $ Mv (Gpr x)
  Affine (M.toList -> [(x, 1)]) n | fitsImm n -> pure $ Addi x n -- TODO: adhoc
  Affine (M.toList -> [(x, 1), (y, 1)]) 0 -> pure $ Add x y
  Affine (M.toList -> [(x, 1), (y, -1)]) 0 -> pure $ Sub x y
  Affine (M.toList -> [(x, -1)]) 0 -> pure $ Neg x
  Affine (M.toList -> [(x, log2 -> Just shamt)]) 0 -> pure $ Slli x shamt
  _ -> Nothing
  where
    fitsImm n = -2048 <= n && n < 2048
    log2 n
      | n > 0, n .&. (n - 1) == 0 = Just (countTrailingZeros n)
      | otherwise = Nothing
