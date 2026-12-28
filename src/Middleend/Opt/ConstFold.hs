module Middleend.Opt.ConstFold (constFold) where

import Basic (Binder (..), Cmp (..), Lit (..), PrimOp (..), compareOf)
import Data.Bits (shiftL, shiftR, xor)
import Data.Map.Strict qualified as M
import Effectful (Eff)
import Effectful.Reader.Static (asks, local, runReader)
import Imm (UImm (..))
import Middleend.KNormal (Exp, GenExp (..))
import Name (Id)

type Env = M.Map Id Lit

constFold :: Exp -> Eff es Exp
constFold = runReader @Env M.empty . go
  where
    lookupM = asks @Env . M.lookup

    valueOf = \case
      Lit lit -> pure $ Just lit
      Var x -> lookupM x
      _ -> pure Nothing

    go = \case
      e@(Lit {}; App {}; Jump {}) -> pure e
      e@(Var x) -> maybe e Lit <$> lookupM x
      e@(PrimOp op) -> do
        args <- traverse lookupM op
        pure $ maybe e Lit (evalOp =<< sequenceA args)
      If cnd thn els -> do
        cnd' <- lookupM cnd
        thn' <- go thn
        els' <- go els
        pure $ case cnd' of
          Just (Bool True) -> thn'
          Just (Bool False) -> els'
          _ -> If cnd thn' els'
      Let binder rhs body -> do
        rhs' <- go rhs
        val <- valueOf rhs'
        Let binder rhs' <$> maybe id (local . M.insert binder.name) val (go body)
      LetRec fundef body -> LetRec <$> traverse go fundef <*> go body
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetTuple binders x body -> LetTuple binders x <$> go body

evalOp :: PrimOp Lit -> Maybe Lit
evalOp = \case
  Not (Bool bool) -> Just $ Bool (not bool)
  Xor (Bool lhs) (Bool rhs) -> Just $ Bool (lhs `xor` rhs)
  Neg (Int int) -> Just $ Int (negate int)
  Add (Int lhs) (Int rhs) -> Just $ Int (lhs + rhs)
  Sub (Int lhs) (Int rhs) -> Just $ Int (lhs - rhs)
  Slli (Int int) (UImm shamt) -> Just $ Int (int `shiftL` fromIntegral shamt)
  Srai (Int int) (UImm shamt) -> Just $ Int (int `shiftR` fromIntegral shamt)
  FNeg (Float float) -> Just $ Float (negate float)
  FAdd (Float lhs) (Float rhs) -> Just $ Float (lhs + rhs)
  FSub (Float lhs) (Float rhs) -> Just $ Float (lhs - rhs)
  FMul (Float lhs) (Float rhs) -> Just $ Float (lhs * rhs)
  FDiv (Float lhs) (Float rhs) -> Just $ Float (lhs / rhs)
  FSqrt (Float float) -> Just $ Float (sqrt float)
  FAbs (Float float) -> Just $ Float (abs float)
  Floor (Float float) -> Just $ Float (fromInteger (floor float))
  Set cmp lhs rhs ->
    Bool <$> case (cmp, lhs, rhs) of
      (ICmp rel, Int l, Int r) -> Just $ compareOf rel l r
      (FCmp rel, Float l, Float r) -> Just $ compareOf rel l r
      _ -> Nothing
  FloatOfInt (Int int) -> Just $ Float (fromIntegral int)
  IntOfFloat (Float float) -> Just $ Int (round float)
  _ -> Nothing
