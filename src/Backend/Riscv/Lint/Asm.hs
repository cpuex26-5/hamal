module Backend.Riscv.Lint.Asm (liftToProgram, ssaNormal, noEntryPreds, noCriticalEdges, matchingArity) where

import Backend.Riscv.Asm (Block (..), FunDef (..), Program (..), Terminator (..))
import Backend.Riscv.Cfg (defsOf, dominators, succs, upwardExposed)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Lint (Lint, Violation (Violation))
import Name (Id)

liftToProgram :: Lint (FunDef x f) -> Lint (Program x f)
liftToProgram lint Program {fundefs, main} = concatMap lint (main : fundefs)

ssaNormal :: Lint (FunDef Id Id)
ssaNormal FunDef {entry, blocks} = uniqueDefs <> defDominatesUse <> noDanglingTargets <> allReachable
  where
    uniqueDefs =
      [ Violation "redefined" name
      | (name, n) <- M.toList $ M.fromListWith (+) $ (,1 :: Int) <$> concatMap defsOf blocks
      , n >= 2
      ]

    visible = M.mapWithKey (\bid doms -> S.fromList $ concatMap defsOf $ M.restrictKeys blocks $ S.delete bid doms) (dominators entry blocks)
    defDominatesUse =
      [ Violation "undominated use" (bid, use)
      | (bid, block) <- M.toList blocks
      , let doms = visible M.! bid
      , use <- S.toList (upwardExposed block)
      , use `S.notMember` doms
      ]

    allBids = M.keysSet blocks
    noDanglingTargets =
      [ Violation "dangling target" (src, dst)
      | (src, block) <- M.toList blocks
      , dst <- succs block
      , dst `S.notMember` allBids
      ]

    reachables = go (S.singleton entry) entry
      where
        go rs u =
          foldl'
            (\acc v -> if v `S.member` acc then acc else go (S.insert v acc) v)
            rs
            (succs (blocks M.! u))
    allReachable = [Violation "unreachable" bid | (bid, _) <- M.toList blocks, bid `S.notMember` reachables]

noEntryPreds :: Lint (FunDef x f)
noEntryPreds FunDef {entry, blocks} =
  [ Violation "entry has preds" bid
  | (bid, block) <- M.toList blocks
  , entry `elem` succs block
  ]

noCriticalEdges :: Lint (FunDef x f)
noCriticalEdges FunDef {blocks} =
  [ Violation "critical edge" [(src, dst) | src <- srcs]
  | dst <- brTargets
  , let srcs = preds M.! dst
  , length srcs > 1
  ]
  where
    brTargets = concat [[thn, els] | (_, Block {term = Br _ _ _ thn els}) <- M.toList blocks]
    preds = M.fromListWith (<>) [(suc, [pre]) | (pre, block) <- M.toList blocks, suc <- succs block]

matchingArity :: Lint (FunDef x f)
matchingArity FunDef {blocks} =
  [ Violation "arity mismatch" (src, dst)
  | (src, Block {term = Jump dst xargs fargs}) <- M.toList blocks
  , let (xlen, flen) = params M.! dst
  , xlen /= length xargs || flen /= length fargs
  ]
  where
    params = M.fromList [(bid, (length xparams, length fparams)) | (bid, Block {xparams, fparams}) <- M.toList blocks]
