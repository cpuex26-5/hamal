module Middleend.Opt.CSE (commonSubexprElim) where

import Basic (Binder (..), PrimOp (..))
import Data.Map.Strict qualified as M
import Effectful (Eff)
import Effectful.Reader.Static (asks, local, runReader)
import Middleend.KNormal (Exp (..))
import Name (Id)

type Env = M.Map (PrimOp Id) Id

canonical :: PrimOp Id -> Maybe (PrimOp Id)
canonical = \case
  e@(Not {}; Neg {}; Sub {}; Slli {}; Srai {}; FNeg {}; FSub {}; FDiv {}; FSqrt {}; FAbs {}; Floor {}; Set {}; Tuple {}; FloatOfInt {}; IntOfFloat {}) -> Just e
  Xor lhs rhs -> Just $ Xor (lhs `min` rhs) (lhs `max` rhs)
  Add lhs rhs -> Just $ Add (lhs `min` rhs) (lhs `max` rhs)
  FAdd lhs rhs -> Just $ FAdd (lhs `min` rhs) (lhs `max` rhs)
  FMul lhs rhs -> Just $ FMul (lhs `min` rhs) (lhs `max` rhs)
  (Array {}; Get {}; Put {}; In {}; Out {}; Coerce {}) -> Nothing

commonSubexprElim :: Exp -> Eff es Exp
commonSubexprElim = runReader @Env M.empty . go
  where
    go = \case
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; App {}; Jump {}) -> pure e
      e@(PrimOp op) ->
        asks (\env -> canonical op >>= (`M.lookup` env)) >>= \case
          Nothing -> pure e
          Just var -> pure (Var var)
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body ->
        go rhs >>= \rhs' -> case rhs' of
          PrimOp op | Just k <- canonical op -> Let binder rhs' <$> local (M.insert k binder.name) (go body)
          _ -> Let binder rhs' <$> go body
      LetRec fb body -> LetRec <$> traverse (local @Env (const M.empty) . go) fb <*> go body
      LetJoin fb body -> LetJoin <$> traverse go fb <*> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body
