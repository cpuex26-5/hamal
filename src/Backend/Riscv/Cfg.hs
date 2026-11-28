module Backend.Riscv.Cfg (unwrapOp, succs, dominators, defsOf, upwardExposed, revPostOrdering) where

import Backend.Riscv.Asm (Block (..), BlockId, Operand (..), Stmt (..), Terminator (..))
import Control.Arrow (Arrow (second))
import Data.Bifoldable (biList)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Name (Id)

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

revPostOrdering :: BlockId -> M.Map BlockId (Block c x f) -> [BlockId]
revPostOrdering entry blocks = reverse $ snd $ go S.empty entry
  where
    go seen start =
      second concat $ mapAccumL postordering seen (succs (blocks M.! start))
      where
        postordering s bid
          | bid `S.member` s = (s, [])
          | otherwise = let (s', ordered) = go s bid in (s', ordered <> [bid])
