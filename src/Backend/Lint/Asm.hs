module Backend.Lint.Asm (liftToProgram, ssaNormal, noEntryPreds, noCriticalEdges, matchingArity, noSpillReload, consistentNextUse) where

import Backend.Asm (Block (..), FunDef (..), Inst (..), Program (..), Stmt (..), Terminator (..))
import Backend.Cfg (definitions, dominators, predecessors, reversePostOrder, successors, upwardExposedUses)
import Backend.Liveness (Liveness (..), NextUse (..), Occ (..), annotateBlock, liveness)
import Data.Bifoldable (biList)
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
      | (name, n) <- M.toList $ M.fromListWith (+) $ (,1 :: Int) <$> concatMap definitions blocks
      , n >= 2
      ]

    visibles = M.mapWithKey (\bid doms -> S.fromList $ concatMap definitions $ M.restrictKeys blocks $ S.delete bid doms) (dominators entry blocks)
    defDominatesUse =
      [ Violation "undominated use" (bid, use)
      | (bid, block) <- M.toList blocks
      , let visible = visibles M.! bid
      , use <- S.toList (upwardExposedUses block)
      , use `S.notMember` visible
      ]

    allBids = M.keysSet blocks
    noDanglingTargets =
      [ Violation "dangling target" (src, dst)
      | (src, block) <- M.toList blocks
      , dst <- successors block
      , dst `S.notMember` allBids
      ]

    reachables = S.fromList $ reversePostOrder entry blocks
    allReachable = [Violation "unreachable" bid | bid <- S.toList $ M.keysSet blocks S.\\ reachables]

noEntryPreds :: Lint (FunDef x f)
noEntryPreds FunDef {entry, blocks} =
  [ Violation "entry has preds" bid
  | (bid, block) <- M.toList blocks
  , entry `elem` successors block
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
    preds = predecessors blocks

matchingArity :: Lint (FunDef x f)
matchingArity FunDef {blocks} =
  [ Violation "arity mismatch" (src, dst)
  | (src, Block {term = Jump dst xargs fargs}) <- M.toList blocks
  , let (xlen, flen) = params M.! dst
  , xlen /= length xargs || flen /= length fargs
  ]
  where
    params = M.fromList [(bid, (length xparams, length fparams)) | (bid, Block {xparams, fparams}) <- M.toList blocks]

noSpillReload :: Lint (FunDef Id Id)
noSpillReload FunDef {blocks} =
  [ Violation "spill/reload" (bid, inst)
  | (bid, Block {body}) <- M.toList blocks
  , Let _ inst@(Spill {}; Reload {}) <- body
  ]

consistentNextUse :: Lint (FunDef Id Id)
consistentNextUse FunDef {entry, blocks} =
  [ Violation "live-in at entry" (S.toList ins)
  | let (xins, fins) = liveIns M.! entry
        ins = xins <> fins
  , not (S.null ins)
  ]
    <> concatMap check (M.toList blocks)
  where
    Liveness {liveIns, liveOuts} = liveness blocks

    check (bid, block) =
      [ Violation "inconsistent next use" (bid, var, pos, next, expect pos var)
      | (pos, defs, uses) <- sites
      , Occ {var, next} <- defs <> uses
      , next /= expect pos var
      ]
      where
        liveOut = liveOuts M.! bid
        sites = sitesOf (annotateBlock liveOut block)
        useAt = M.fromListWith (flip (<>)) [(var, [pos]) | (pos, _, uses) <- sites, Occ {var} <- uses]
        expect pos var = case dropWhile (<= pos) (M.findWithDefault [] var useAt) of
          q : _ -> At q
          []
            | var `S.member` uncurry (<>) liveOut -> LiveOut
            | otherwise -> Never

-- | [(pos, defs, uses)]
sitesOf :: Block c a a -> [(Int, [a], [a])]
sitesOf Block {xparams, fparams, body, term} =
  (-1, xparams <> fparams, [])
    : [(i, foldMap biList dst, biList inst) | (i, Let dst inst) <- zip [0 ..] body]
      <> [(length body, [], biList term)]
