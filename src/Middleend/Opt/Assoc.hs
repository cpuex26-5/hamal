module Middleend.Opt.Assoc (assocLet) where

import Middleend.KNormal (Exp, GenExp (..))

assocLet :: Exp -> Exp
assocLet = \case
  e@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> e
  If cnd thn els -> If cnd (assocLet thn) (assocLet els)
  Let binder rhs body -> go (assocLet rhs)
    where
      go = \case
        e@(Lit {}; Var {}; PrimOp {}; If {}; App {}; Jump {}; LetJoin {}) -> Let binder e (assocLet body)
        Let binder' rhs' body' -> Let binder' rhs' (go body')
        LetRec fundef body' -> LetRec fundef (go body')
        LetTuple binders rhs' body' -> LetTuple binders rhs' (go body')
  LetRec fundef body -> LetRec (assocLet <$> fundef) (assocLet body)
  LetJoin fundef body -> LetJoin (assocLet <$> fundef) (assocLet body)
  LetTuple binders rhs body -> LetTuple binders rhs (assocLet body)
