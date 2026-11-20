module Middleend.Lint.Closure (closedFunDef, closedMain) where

import Basic (Binder (..))
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Lint (Lint, Violation (..))
import Middleend.Closure (Captured (..), FunDef (..), Program (..), freeVars)

closedFunDef :: Lint Program
closedFunDef Program {statics, fundefs} =
  [ Violation "free in fundef" (fd.binder.name, x)
  | fd <- fundefs
  , let binders = fd.params <> foldMap (.formalFv) fd.captured
        bound = S.fromList ((.name) <$> binders) <> S.fromList ((.self) <$> toList fd.captured) <> M.keysSet statics
  , x <- S.toList (freeVars fd.rhs S.\\ bound)
  ]

closedMain :: Lint Program
closedMain Program {main} = [Violation "free in main" x | x <- S.toList (freeVars main)]
