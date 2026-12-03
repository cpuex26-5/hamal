module Backend.Lint.Spill (noLiveIns) where

import Backend.Asm (FunDef (..))
import Backend.Liveness (liveIns)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Lint (Lint, Violation (..))
import Name (Id)

noLiveIns :: Lint (FunDef Id Id)
noLiveIns FunDef {blocks} =
  [ Violation "liveIn after spill" (bid, S.toList liveIn)
  | (bid, liveIn) <- M.toList (liveIns blocks)
  , not (S.null liveIn)
  ]
