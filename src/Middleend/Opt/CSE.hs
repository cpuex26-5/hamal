module Middleend.Opt.CSE (commonSubexprElim) where

import Basic (Binder (..), PrimOp (..))
import Data.Map.Strict qualified as M
import Middleend.KNormal (Exp, GenExp (..))
import Name (Id)

canonical :: PrimOp Id -> Maybe (PrimOp Id)
canonical = \case
  e@(Not {}; Neg {}; Sub {}; Slli {}; Srai {}; FNeg {}; FSub {}; FDiv {}; FSqrt {}; FAbs {}; Floor {}; Set {}; Tuple {}; FloatOfInt {}; IntOfFloat {}) -> Just e
  Xor lhs rhs -> Just $ Xor (lhs `min` rhs) (lhs `max` rhs)
  Add lhs rhs -> Just $ Add (lhs `min` rhs) (lhs `max` rhs)
  FAdd lhs rhs -> Just $ FAdd (lhs `min` rhs) (lhs `max` rhs)
  FMul lhs rhs -> Just $ FMul (lhs `min` rhs) (lhs `max` rhs)
  (Array {}; Get {}; Put {}; In {}; Out {}; Coerce {}) -> Nothing

commonSubexprElim :: Exp -> Exp
commonSubexprElim = go M.empty
  where
    go env = \case
      e@(Lit {}; Var {}; App {}; Jump {}) -> e
      e@(PrimOp op) -> maybe e Var (canonical op >>= (`M.lookup` env))
      If cnd thn els -> If cnd (go env thn) (go env els)
      Let binder rhs body -> case go env rhs of
        rhs'@(PrimOp op) | Just k <- canonical op -> Let binder rhs' (go (M.insert k binder.name env) body)
        rhs' -> Let binder rhs' (go env body)
      LetRec fundef body -> LetRec (go M.empty <$> fundef) (go env body)
      LetJoin fundef body -> LetJoin (go env <$> fundef) (go env body)
      LetTuple binders rhs body -> LetTuple binders rhs (go env body)
