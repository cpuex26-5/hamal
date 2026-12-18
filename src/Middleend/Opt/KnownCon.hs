module Middleend.Opt.KnownCon (knownConstructor) where

import Basic (Binder (..), PrimOp (..))
import Data.Map.Strict qualified as M
import Effectful (Eff)
import Effectful.Reader.Static (asks, local, runReader)
import Middleend.KNormal (Exp (..))
import Name (Id)

type Env = M.Map Id [Id]

knownConstructor :: Exp -> Eff es Exp
knownConstructor = runReader @Env M.empty . go
  where
    go = \case
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> case rhs of
        PrimOp (Tuple vars) -> Let binder <$> go rhs <*> local (M.insert binder.name vars) (go body)
        _ -> Let binder <$> go rhs <*> go body
      LetRec fb body -> LetRec <$> traverse (local @Env (const M.empty) . go) fb <*> go body
      LetJoin fb body -> LetJoin <$> traverse go fb <*> go body
      LetTuple binders rhs body ->
        asks @Env (M.lookup rhs) >>= \case
          Nothing -> LetTuple binders rhs <$> local (M.insert rhs ((.name) <$> binders)) (go body)
          Just vars -> foldr (\(binder, var) k -> Let binder (Var var) <$> k) (go body) (zip binders vars)
