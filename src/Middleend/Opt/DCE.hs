module Middleend.Opt.DCE (deadCodeElim) where

import Basic (Binder (..), PrimOp (..))
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..), freeVars)

isPure :: Exp -> Bool
isPure = \case
  (Unit; Bool {}; Int {}; Float {}; Var {}) -> True
  (App {}; Jump {}) -> False
  PrimOp op -> isPureOp op
  If _ thn els -> isPure thn && isPure els
  Let _ rhs body -> isPure rhs && isPure body
  LetRec _ body -> isPure body
  LetJoin _ body -> isPure body
  LetTuple _ _ body -> isPure body
  where
    isPureOp = \case
      (Not {}; Xor {}; Neg {}; Add {}; Sub {}; Slli {}; Srai {}; FNeg {}; FAbs {}; FAdd {}; FSub {}; FMul {}; FDiv {}; FSqrt {}; Tuple {}; Array {}; Get {}; Floor {}; Set {}; FloatOfInt {}; IntOfFloat {}; Coerce {}) -> True
      (Put {}; In {}; Out {}) -> False

deadCodeElim :: (Log :> es) => Exp -> Eff es Exp
deadCodeElim = go
  where
    prune live binder kept body
      | live = pure kept
      | otherwise = do
          logMsg $ "eliminating variable: " <> show binder
          pure body

    go = \case
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> do
        rhs' <- go rhs
        body' <- go body
        prune (not (isPure rhs') || binder.name `S.member` freeVars body') binder (Let binder rhs' body') body'
      LetRec fb@FunBind {name, rhs} body -> do
        rhs' <- go rhs
        body' <- go body
        prune (name `S.member` freeVars body') name (LetRec fb {rhs = rhs'} body') body'
      LetJoin fb@FunBind {name, rhs} body -> do
        rhs' <- go rhs
        body' <- go body
        prune (name `S.member` freeVars body') name (LetJoin fb {rhs = rhs'} body') body'
      LetTuple binders rhs body -> do
        body' <- go body
        let bodyFv = freeVars body'
        prune (any (\b -> b.name `S.member` bodyFv) binders) binders (LetTuple binders rhs body') body'
