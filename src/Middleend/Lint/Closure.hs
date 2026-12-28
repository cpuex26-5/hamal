module Middleend.Lint.Closure (closedFunDef, closedMain) where

import Basic (Binder (..))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Lint (Lint, Violation (..))
import Middleend.Closure (FunDef (..), Program (..), freeVars)

closedFunDef :: Lint Program
closedFunDef Program {statics, fundefs} =
  [ Violation "free in fundef" (name, x)
  | FunDef {name, params, rhs} <- fundefs
  , let bound = S.fromList ((.name) <$> params) <> M.keysSet statics
  , x <- S.toList (freeVars rhs S.\\ bound)
  ]

closedMain :: Lint Program
closedMain Program {main} = [Violation "free in main" x | x <- S.toList (freeVars main)]
