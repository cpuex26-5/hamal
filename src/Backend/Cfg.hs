module Backend.Cfg (successors, predecessors, reversePostOrder, dominatorTree, dominanceFrontiers) where

import Backend.Asm (Block (..), BlockId, Terminator (..))
import Data.Bifunctor (second)
import Data.Foldable (maximumBy)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as M
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Tree (Tree (..), unfoldTree)
import Fixpoint (fixpoint)
import Prelude hiding (pred, succ)

successors :: Block c x f -> [BlockId]
successors Block {term} = case term of
  Jump target _ _ -> [target]
  Br _ _ _ thn els -> [thn, els]
  (Ret {}; RetUnit {}; Halt {}) -> []

predecessors :: M.Map BlockId (Block c x f) -> M.Map BlockId [BlockId]
predecessors blocks =
  M.map S.toList . M.fromListWith (<>) $
    [(bid, S.empty) | bid <- M.keys blocks]
      <> [(succ, S.singleton pred) | (pred, block) <- M.toList blocks, succ <- successors block]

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

dominatorTree :: BlockId -> M.Map BlockId (Block c x f) -> Tree (BlockId, Block c x f)
dominatorTree entry blocks = unfoldTree (\bid -> ((bid, blocks M.! bid), M.findWithDefault [] bid children)) entry
  where
    idoms = M.mapWithKey (\bid -> maximumBy (comparing depth) . S.delete bid) (M.delete entry doms)
    rpo = reversePostOrder entry blocks
    children = M.fromListWith (flip (<>)) [(idoms M.! bid, [bid]) | bid <- rpo, bid /= entry]

    depth bid = S.size (doms M.! bid)
    doms = fixpoint step top
      where
        bids = M.keysSet blocks
        top = M.fromList $ (entry, S.singleton entry) : [(bid, bids) | bid <- S.toList bids, bid /= entry]

        preds = predecessors blocks
        step s = M.mapWithKey f s
          where
            f bid _
              | bid == entry = S.singleton entry
              | otherwise = S.insert bid $ foldr1 S.intersection [s M.! pred | pred <- preds M.! bid]

dominanceFrontiers :: Tree (BlockId, Block c x f) -> M.Map BlockId (S.Set BlockId)
dominanceFrontiers (Node (bid, block) subtrees) = M.insert bid frontier below
  where
    below = foldMap dominanceFrontiers subtrees
    children = [child | Node (child, _) _ <- subtrees]
    -- DF(n) = (succ(n) ∪ ⋃_(c in children) DF(c)) \ children
    frontier = (S.fromList (successors block) <> foldMap (below M.!) children) S.\\ S.fromList children
