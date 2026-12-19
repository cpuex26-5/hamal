module Middleend.Opt.Loopify (loopify) where

import Basic (Binder (..))
import Data.Bitraversable (bitraverse)
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..))
import Name (Fresh, Id, refresh, refreshAnn)

loopify :: (Fresh :> es, Log :> es) => Exp -> Eff es Exp
loopify = \case
  e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}) -> pure e
  If cnd thn els -> If cnd <$> loopify thn <*> loopify els
  Let binder rhs body -> Let binder <$> loopify rhs <*> loopify body
  LetRec fb@FunBind {name, params, rhs} body
    | not (S.null tails) && S.singleton name == tails -> do
        logMsg $ "loopifying " <> show name
        join <- refreshAnn "join" name
        params' <- traverse (bitraverse refresh pure) params
        let joinRhs = tailToJoin join rhs
            rhs' = LetJoin (fb {name = join, rhs = joinRhs}) (Jump join ((.name) <$> params'))
        LetRec (fb {params = params', rhs = rhs'}) <$> loopify body
    | otherwise -> do
        rhs' <- loopify rhs
        LetRec fb {rhs = rhs'} <$> loopify body
    where
      tails = allTailCalls rhs
  LetJoin fb@FunBind {rhs} body -> do
    rhs' <- loopify rhs
    LetJoin (fb {rhs = rhs'}) <$> loopify body
  LetTuple binders rhs body -> LetTuple binders rhs <$> loopify body

allTailCalls :: Exp -> S.Set Id
allTailCalls = \case
  App fun _ -> S.singleton fun
  Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {} -> S.empty
  If _ thn els -> allTailCalls thn <> allTailCalls els
  Let _ _ body -> allTailCalls body
  LetRec _ body -> allTailCalls body
  LetJoin _ body -> allTailCalls body
  LetTuple _ _ body -> allTailCalls body

tailToJoin :: Id -> Exp -> Exp
tailToJoin join = go
  where
    go = \case
      App _ args -> Jump join args
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {}) -> e
      If cnd thn els -> If cnd (go thn) (go els)
      Let binder rhs body -> Let binder rhs (go body)
      LetRec fb body -> LetRec fb (go body)
      LetJoin fb body -> LetJoin fb (go body)
      LetTuple binders rhs body -> LetTuple binders rhs (go body)
