module Backend.Riscv.Lint.Asm (ssaNormal, noEntryPreds, noCriticalEdges, matchingArity) where

import Backend.Riscv.Asm (Block (..), BlockId, FunDef (..), Operand (..), Stmt (..), Terminator (..))
import Data.Bifoldable (biList)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumL)
import Lint (Lint, Violation (Violation))
import Name (Id)
import Prettyprinter (Pretty)

unwrapOp :: Operand c a a -> a
unwrapOp = \case
  OpX x -> x
  OpF f -> f

succs :: Block c x f -> [BlockId]
succs Block {term} = case term of
  Jump dst _ _ -> [dst]
  Br _ _ _ thn els -> [thn, els]
  (Ret {}; RetUnit {}; TailCall {}; Halt {}) -> []

dominators :: BlockId -> M.Map BlockId (Block c x f) -> M.Map BlockId (S.Set BlockId)
dominators entry blocks = fixpoint step top
  where
    fixpoint f x
      | x' == x = x
      | otherwise = fixpoint f x'
      where
        x' = f x

    top = M.fromList $ (entry, S.singleton entry) : [(bid, allBids) | bid <- S.toList allBids, bid /= entry]
      where
        allBids = M.keysSet blocks

    step doms = M.mapWithKey f doms
      where
        f bid _
          | bid == entry = S.singleton entry
          | otherwise =
              let preds = predecessors M.! bid
               in S.insert bid $ foldr1 S.intersection [doms M.! pre | pre <- S.toList preds]

    predecessors = M.fromListWith (<>) [(suc, S.singleton pre) | (pre, block) <- M.toList blocks, suc <- succs block]

defsOf :: Block c Id Id -> [Id]
defsOf Block {xparams, fparams, body} = xparams <> fparams <> [unwrapOp op | Let (Just op) _ <- body]

upwardExposed :: Block c Id Id -> S.Set Id
upwardExposed Block {xparams, fparams, body, term} = S.unions bodyUes <> (termUe S.\\ bodyDefs)
  where
    termUe = S.fromList (biList term)
    (bodyDefs, bodyUes) =
      mapAccumL
        ( \defs (Let op inst) ->
            let defs' = maybe defs ((`S.insert` defs) . unwrapOp) op
             in (defs', S.fromList (biList inst) S.\\ defs')
        )
        (S.fromList (xparams <> fparams))
        body

ssaNormal :: Lint (FunDef Id Id)
ssaNormal FunDef {entry, blocks} = uniqueDefs <> defDominatesUse <> noDanglingTargets <> allReachable
  where
    uniqueDefs = [Violation "redefined" name | (name, n) <- M.toList $ M.fromListWith (+) $ (,1 :: Int) <$> concatMap defsOf blocks, n >= 2]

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

matchingArity :: (Show x, Pretty x, Show f, Pretty f) => Lint (FunDef x f)
matchingArity FunDef {blocks} =
  [ Violation "arity mismatch" (src, term)
  | (src, Block {term = term@(Jump dst xargs fargs)}) <- M.toList blocks
  , let (xlen, flen) = params M.! dst
  , xlen /= length xargs || flen /= length fargs
  ]
  where
    params = M.fromList [(bid, (length xparams, length fparams)) | (bid, Block {xparams, fparams}) <- M.toList blocks]
