module Backend.Riscv.Cfg (successors, predecessors, dominators, defsOf, upwardExposed, reversePostOrder) where

import Backend.Riscv.Asm (Block (..), BlockId, Stmt (..), Terminator (..), unwrapOp)
import Data.Bifoldable (biList)
import Data.Bifunctor (second)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Name (Id)

successors :: Block c x f -> [BlockId]
successors Block {term} = case term of
  Jump dst _ _ -> [dst]
  Br _ _ _ thn els -> [thn, els]
  (Ret {}; RetUnit {}; TailCall {}; Halt {}) -> []

predecessors :: M.Map BlockId (Block c x f) -> M.Map BlockId [BlockId]
predecessors blocks = M.map S.toList $ M.fromListWith (<>) [(succs, S.singleton pre) | (pre, block) <- M.toList blocks, succs <- successors block]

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

    preds = predecessors blocks
    step doms = M.mapWithKey f doms
      where
        f bid _
          | bid == entry = S.singleton entry
          | otherwise = S.insert bid $ foldr1 S.intersection [doms M.! pre | pre <- preds M.! bid]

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
