module Backend.Cfg (successors, predecessors, dominators, immediateDominators, dominatorTree, dominanceFrontiers, definitions, upwardExposedUses, reversePostOrder, traverseBlocksInRPO) where

import Backend.Asm (Block (..), BlockId, FunDef (..), Stmt (..), Terminator (..), unwrapOp)
import Data.Bifoldable (biList)
import Data.Bifunctor (second)
import Data.Foldable (maximumBy)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as M
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Tree (Tree, unfoldTree)
import Fixpoint (fixpoint)
import Prelude hiding (pred)

successors :: Block c x f -> [BlockId]
successors Block {term} = case term of
  Jump target _ _ -> [target]
  Br _ _ _ thn els -> [thn, els]
  (Ret {}; RetUnit {}; Halt {}) -> []

predecessors :: M.Map BlockId (Block c x f) -> M.Map BlockId [BlockId]
predecessors blocks = M.map S.toList $ M.fromListWith (<>) [(succs, S.singleton pred) | (pred, block) <- M.toList blocks, succs <- successors block]

dominators :: BlockId -> M.Map BlockId (Block c x f) -> M.Map BlockId (S.Set BlockId)
dominators entry blocks = fixpoint step top
  where
    top = M.fromList $ (entry, S.singleton entry) : [(bid, bids) | bid <- S.toList bids, bid /= entry]
      where
        bids = M.keysSet blocks

    preds = predecessors blocks
    step doms = M.mapWithKey f doms
      where
        f bid _
          | bid == entry = S.singleton entry
          | otherwise = S.insert bid $ foldr1 S.intersection [doms M.! pred | pred <- preds M.! bid]

immediateDominators :: BlockId -> M.Map BlockId (Block c x f) -> M.Map BlockId BlockId
immediateDominators entry blocks = M.mapWithKey (\bid -> maximumBy (comparing depth) . S.delete bid) (M.delete entry doms)
  where
    doms = dominators entry blocks
    depth bid = S.size (doms M.! bid)

dominatorTree :: BlockId -> M.Map BlockId (Block c x f) -> Tree BlockId
dominatorTree entry blocks = unfoldTree (\bid -> (bid, M.findWithDefault [] bid children)) entry
  where
    idoms = immediateDominators entry blocks
    children = M.fromListWith (<>) [(parent, [child]) | (child, parent) <- M.toList idoms]

dominanceFrontiers :: BlockId -> M.Map BlockId (Block c x f) -> M.Map BlockId (S.Set BlockId)
dominanceFrontiers entry blocks = M.unionWith (<>) (S.empty <$ blocks) frontiers
  where
    idom = immediateDominators entry blocks
    frontiers =
      M.fromListWith
        (<>)
        [ (runner, S.singleton bid)
        | (bid, preds) <- M.toList (predecessors blocks)
        , pred <- preds
        , runner <- takeWhile (/= idom M.! bid) (iterate (idom M.!) pred)
        ]

definitions :: Block c v v -> [v]
definitions Block {xparams, fparams, body} = xparams <> fparams <> [unwrapOp dst | Let (Just dst) _ <- body]

upwardExposedUses :: (Ord v) => Block c v v -> S.Set v
upwardExposedUses Block {xparams, fparams, body, term} = S.unions bodyUes <> (termUe S.\\ bodyDefs)
  where
    termUe = S.fromList (biList term)
    (bodyDefs, bodyUes) =
      mapAccumL
        ( \defs (Let dst inst) ->
            let defs' = maybe defs ((`S.insert` defs) . unwrapOp) dst
             in (defs', S.fromList (biList inst) S.\\ defs')
        )
        (S.fromList (xparams <> fparams))
        body

reversePostOrder :: BlockId -> M.Map BlockId (Block c x f) -> [BlockId]
reversePostOrder entry blocks = reverse $ snd $ go S.empty entry
  where
    go seen start =
      second (\l -> concat l <> [start]) $
        mapAccumL postordering (S.insert start seen) (successors (blocks M.! start))
      where
        postordering s bid
          | bid `S.member` s = (s, [])
          | otherwise = go s bid

traverseBlocksInRPO :: (Applicative m) => (forall r. Block r x f -> m (Block r x' f')) -> FunDef x f -> m (FunDef x' f')
traverseBlocksInRPO f FunDef {label, ret, entry, blocks} =
  FunDef label ret entry . M.fromList <$> traverse (\bid -> (bid,) <$> f (blocks M.! bid)) (reversePostOrder entry blocks)
