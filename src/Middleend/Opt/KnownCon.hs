module Middleend.Opt.KnownCon (knownConstructor) where

import Basic (Binder (..), PrimOp (..))
import Data.Map.Strict qualified as M
import Middleend.KNormal (Exp, GenExp (..))

knownConstructor :: Exp -> Exp
knownConstructor = go M.empty
  where
    go env = \case
      e@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> e
      If cnd thn els -> If cnd (go env thn) (go env els)
      Let binder rhs body -> case rhs of
        PrimOp (Tuple vars) -> Let binder (go env rhs) (go (M.insert binder.name vars env) body)
        _ -> Let binder (go env rhs) (go env body)
      LetRec fundef body -> LetRec (go M.empty <$> fundef) (go env body)
      LetJoin fundef body -> LetJoin (go env <$> fundef) (go env body)
      LetTuple binders rhs body -> case M.lookup rhs env of
        Nothing -> LetTuple binders rhs (go (M.insert rhs ((.name) <$> binders) env) body)
        Just vars -> foldr (uncurry Let) (go env body) (zip binders (Var <$> vars))
