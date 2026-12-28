module Middleend.Opt.Localize (localizeConsts) where

import Basic (Binder (..), Lit (..))
import Control.Monad (unless)
import Data.Map.Strict qualified as M
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp, FunDef (..), GenExp (..), freeVars, subst)
import Name (Fresh, Id, refresh)
import Type (litType)
import Type qualified as T

type Env = M.Map Id Lit

localizeConsts :: (Fresh :> es, Log :> es) => Exp -> Eff es Exp
localizeConsts = runReader @Env M.empty . go
  where
    go = \case
      e@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs@(Lit lit) body -> Let binder rhs <$> local (M.insert binder.name lit) (go body)
      Let binder rhs body -> Let binder <$> go rhs <*> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetRec fundef body -> do
        consts <- asks (`M.restrictKeys` freeVars fundef.rhs)
        copies <- M.traverseWithKey (\x lit -> (,lit) <$> refresh x) consts
        unless (null copies) . logMsg $ "localizing constants in " <> show fundef.name <> ": " <> show (M.toList copies)
        LetRec <$> traverse (go . localize copies) fundef <*> go body

    localize copies rhs = foldr bindConst (subst (fst <$> copies) rhs) copies
    bindConst (name, lit) = Let (Binder name (T.Type (litType lit))) (Lit lit)
