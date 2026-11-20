module Middleend.Opt.Assoc (assocLet) where

import Middleend.KNormal (Exp (..))

assocLet :: Exp -> Exp
assocLet = \case
  e@(Unit {}; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}) -> e
  If cnd thn els -> If cnd (assocLet thn) (assocLet els)
  Let binder rhs body -> go (assocLet rhs)
    where
      go = \case
        e@(Unit {}; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; If {}; App {}) -> Let binder e (assocLet body)
        Let binder' rhs' body' -> Let binder' rhs' (go body')
        LetRec funbind body' -> LetRec funbind (go body')
        LetTuple binders rhs' body' -> LetTuple binders rhs' (go body')
  LetRec funbind body -> LetRec (assocLet <$> funbind) (assocLet body)
  LetTuple binders rhs body -> LetTuple binders rhs (assocLet body)
