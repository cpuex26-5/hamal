module Middleend.Opt.Loopify (loopify) where

import Basic (Binder (..))
import Data.Bitraversable (bitraverse)
import Data.Function (applyWhen)
import Data.List (transpose)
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
    | not (null tailFuns) && S.singleton name == S.fromList tailFuns -> do
        logMsg $ "loopifying " <> show name
        join <- refreshAnn "join" name
        params' <- traverse (bitraverse refresh pure) params
        let isJoinParams = fmap ((/= 1) . S.size . S.fromList) . transpose $ ((.name) <$> params) : tailArgs
            filterJoinParams :: [a] -> [a]
            filterJoinParams = fmap snd . filter fst . zip isJoinParams
            joinRhs = tailToJoin filterJoinParams join rhs
            letJoin =
              LetJoin
                ( fb
                    { name = join
                    , params = filterJoinParams params
                    , rhs =
                        joinRhs
                    }
                )
                (Jump join (filterJoinParams ((.name) <$> params')))
            rhs' = foldr (\(j, p, p') k -> applyWhen (not j) (Let p (Var p'.name)) k) letJoin (zip3 isJoinParams params params')
        LetRec (fb {params = params', rhs = rhs'})
          <$> loopify body
    | otherwise -> do
        rhs' <- loopify rhs
        LetRec fb {rhs = rhs'} <$> loopify body
    where
      (tailFuns, tailArgs) = unzip (allTailCalls rhs)
  LetJoin fb@FunBind {rhs} body -> do
    rhs' <- loopify rhs
    LetJoin (fb {rhs = rhs'}) <$> loopify body
  LetTuple binders rhs body -> LetTuple binders rhs <$> loopify body

allTailCalls :: Exp -> [(Id, [Id])]
allTailCalls = \case
  App fun args -> [(fun, args)]
  Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {} -> []
  If _ thn els -> allTailCalls thn <> allTailCalls els
  Let _ _ body -> allTailCalls body
  LetRec _ body -> allTailCalls body
  LetJoin _ body -> allTailCalls body
  LetTuple _ _ body -> allTailCalls body

tailToJoin :: ([Id] -> [Id]) -> Id -> Exp -> Exp
tailToJoin filterJoinParams join = go
  where
    go = \case
      App _ args -> Jump join (filterJoinParams args)
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {}) -> e
      If cnd thn els -> If cnd (go thn) (go els)
      Let binder rhs body -> Let binder rhs (go body)
      LetRec fb body -> LetRec fb (go body)
      LetJoin fb body -> LetJoin fb (go body)
      LetTuple binders rhs body -> LetTuple binders rhs (go body)
