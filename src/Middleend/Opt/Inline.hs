module Middleend.Opt.Inline (inlining) where

import Basic (Binder (..))
import Data.Function (applyWhen)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp, FunDef (..), GenExp (..), alphaRename, freeVars, subst, universe)
import Name (Fresh, Id)

type Env = M.Map Id (FunDef Id Exp)

inlining :: (Fresh :> es, Log :> es) => Int -> Exp -> Eff es Exp
inlining threshold = runReader @Env M.empty . go
  where
    go = \case
      e@(Lit {}; Var {}; PrimOp {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> Let binder <$> go rhs <*> go body
      LetRec fundef body -> do
        fundef' <- traverse go fundef
        LetRec fundef' <$> local (applyWhen (inlinable fundef') (M.insert fundef'.name fundef')) (go body)
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body
      e@(App fun args) ->
        asks (M.lookup fun) >>= \case
          Nothing -> pure e
          Just FunDef {params, rhs} -> do
            logMsg $ "inlining: " <> show fun
            subst (M.fromList (zip ((.name) <$> params) args)) <$> alphaRename rhs

    inlinable FunDef {name, rhs} = length (universe rhs) <= threshold && name `S.notMember` freeVars rhs
