module Backend.Opt.DDE (deadDefElim) where

import Backend.Asm (Block (..), BlockId, FunDef (..), Inst (..), Program, Stmt (..), mapBlocks, mapFunDefs, unwrapOp)
import Data.Bifoldable (biList)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Name (Id)

hasEffect :: Inst c x f -> Bool
hasEffect = \case
  (Store {}; Call {}; Spill {}; Out {}) -> True
  (Alloc {}; AllocDyn {}; In {}) -> True
  (Mv {}; Reload {}) -> False
  (Li {}; La {}; Lw {}; Xor {}; Xori {}; Neg {}; Add {}; Addi {}; Sub {}; Slli {}; Srai {}; Slt {}; Seqz {}; Snez {}; Feq {}; Flt {}; Fle {}; IntOfFloat {}; BitsOfFloat {}) -> False
  (FLi {}; FLw {}; FAdd {}; FNeg {}; FSub {}; FMul {}; FDiv {}; FSqrt {}; FAbs {}; Floor {}; FloatOfInt {}; FloatOfBits {}) -> False

deadDefElim :: Program Id Id -> Program Id Id
deadDefElim = mapFunDefs \fundef@FunDef {blocks} ->
  let live = liveVars blocks
      isLive (Let dst inst) = hasEffect inst || any ((`S.member` live) . unwrapOp) dst
   in mapBlocks (\block -> block {body = filter isLive block.body}) fundef

liveVars :: M.Map BlockId (Block r Id Id) -> S.Set Id
liveVars blocks = reachable (\var -> M.findWithDefault [] var uses) roots
  where
    roots =
      concat [biList inst | Block {body} <- M.elems blocks, Let _ inst <- body, hasEffect inst]
        <> concat [biList term | Block {term} <- M.elems blocks]
    uses =
      M.fromList
        [ (unwrapOp dst, biList inst)
        | Block {body} <- M.elems blocks
        , Let (Just dst) inst <- body
        ]

reachable :: (Ord a) => (a -> [a]) -> [a] -> S.Set a
reachable f = go S.empty
  where
    go = foldl' step
    step reaches next
      | next `S.member` reaches = reaches
      | otherwise = go (S.insert next reaches) (f next)
