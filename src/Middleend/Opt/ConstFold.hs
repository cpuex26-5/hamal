module Middleend.Opt.ConstFold (constFold) where

import Basic (Binder (..), Cmp (..), Lit (..), PrimOp (..), compareOf)
import Data.Bits (shiftL, shiftR, xor)
import Data.Map.Strict qualified as M
import Imm (UImm (..))
import Middleend.KNormal (Exp, GenExp (..))

constFold :: Exp -> Exp
constFold = go M.empty
  where
    go env = \case
      e@(Lit {}; App {}; Jump {}) -> e
      e@(Var x) -> maybe e Lit (M.lookup x env)
      e@(PrimOp op) -> maybe e Lit (evalOp =<< traverse (`M.lookup` env) op)
      If cnd thn els -> case M.lookup cnd env of
        Just (Bool True) -> go env thn
        Just (Bool False) -> go env els
        _ -> If cnd (go env thn) (go env els)
      Let binder rhs body -> case go env rhs of
        Lit lit -> Let binder (Lit lit) (go (M.insert binder.name lit env) body)
        rhs' -> Let binder rhs' (go env body)
      LetRec fundef body -> LetRec (go env <$> fundef) (go env body)
      LetJoin fundef body -> LetJoin (go env <$> fundef) (go env body)
      LetTuple binders rhs body -> LetTuple binders rhs (go env body)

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
