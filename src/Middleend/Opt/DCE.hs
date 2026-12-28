module Middleend.Opt.DCE (deadCodeElim) where

import Basic (Binder (..), PrimOp (..))
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Effectful.Writer.Static.Local (listen, runWriter, tell)
import Log (Log, logMsg)
import Middleend.KNormal (Exp, FunDef (..), GenExp (..))
import Name (Id)

isPure :: Exp -> Bool
isPure = \case
  (Lit {}; Var {}) -> True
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
deadCodeElim = fmap fst . runWriter @(S.Set Id) . go
  where
    go = \case
      e@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> e <$ tell (foldMap S.singleton e)
      If cnd thn els -> tell (S.singleton cnd) *> (If cnd <$> go thn <*> go els)
      Let binder rhs body -> do
        (body', used) <- listen (go body)
        if binder.name `S.member` used || not (isPure rhs)
          then (\rhs' -> Let binder rhs' body') <$> go rhs
          else eliminate [binder.name] body'
      LetRec fundef body -> do
        (body', used) <- listen (go body)
        if fundef.name `S.member` used
          then (`LetRec` body') <$> traverse go fundef
          else eliminate [fundef.name] body'
      LetJoin fundef body -> do
        (body', used) <- listen (go body)
        if fundef.name `S.member` used
          then (`LetJoin` body') <$> traverse go fundef
          else eliminate [fundef.name] body'
      LetTuple binders rhs body -> do
        (body', used) <- listen (go body)
        let names = (.name) <$> binders
        if any (`S.member` used) names
          then LetTuple binders rhs body' <$ tell (S.singleton rhs)
          else eliminate names body'

    eliminate names body = body <$ logMsg ("eliminating variable: " <> show names)
