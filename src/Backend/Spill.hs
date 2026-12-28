module Backend.Spill (spill) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), Terminator (..), mapFunDefs, operands, unwrapOp)
import Backend.Cfg (predecessors, reversePostOrder)
import Backend.Liveness (NextUse (..), Occ (..), annotateFun, forget, nextUseIns)
import Backend.Ssa (Orig (..))
import Data.Biapplicative (biliftA2)
import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.Functor qualified as F
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (maybeToList)
import Data.Set qualified as S
import Data.Traversable (mapAccumL)
import Name (Id)

type Workset = M.Map Id NextUse

type Worksets = (Workset, Workset)

spill :: Program Id Id -> Program Orig Orig
spill = bimap Orig Orig . mapFunDefs spillFun

spillFun :: FunDef Id Id -> FunDef Id Id
spillFun fundef = case annotateFun fundef of
  FunDef {label, ret, entry, blocks} -> FunDef label ret entry blocks'
    where
      (wsOut, F.unzip . M.fromList -> (wsIn, uncoupled)) = mapAccumL visit mempty (reversePostOrder entry blocks)
      coupled = M.mapWithKey couple uncoupled
      blocks' = M.map (insertSpills reloaded) coupled

      reloaded =
        S.fromList
          [ var
          | Block {body} <- M.elems coupled
          , Let _ (Reload (SpillSlot var)) <- body
          ]

      preds = predecessors blocks
      nextIns = nextUseIns fundef
      remats =
        M.fromList
          [ (occ.var, stmt)
          | Block {body} <- M.elems blocks
          , stmt@(Let (Just (unwrapOp -> occ)) inst) <- body
          , rematerializable inst
          ]

      visit outs bid = (M.insert bid outWss outs, (bid, (inWss, block')))
        where
          block@Block {xparams, fparams} = blocks M.! bid
          (block', outWss) = insertReloads remats inWss block
          (xins, fins) =
            foldl'
              (biliftA2 M.intersection M.intersection)
              (nextIns M.! bid)
              [out | p <- preds M.! bid, out <- maybeToList (M.lookup p outs)]
          inWss =
            ( limit (length xabi.pool - length xparams) xins
            , limit (length fabi.pool - length fparams) fins
            )

      couple bid block@Block {body, term} = case term of
        Jump target _ _ -> block {body = body <> reloads remats missings}
          where
            inWss = wsIn M.! target
            outWss = wsOut M.! bid
            missings = biliftA2 missing missing inWss outWss
            missing win out = M.keys (win M.\\ out)
        _ -> block

rematerializable :: Inst c x f -> Bool
rematerializable = \case
  (Li {}; La {}) -> True
  FLi {} -> True
  _ -> False

insertReloads :: M.Map Id (Stmt Occ Occ) -> Worksets -> Block c Occ Occ -> (Block c Id Id, Worksets)
insertReloads remats inWss block@Block {xparams, fparams, body, term} =
  ((forget block) {body = concat body' <> termReloads}, outWss)
  where
    paramWss = biDisplace (xparams, fparams) inWss
    (bodyWss, body') = mapAccumL step paramWss body
    (outWss, termReloads) = use (operands term) bodyWss

    step wss stmt@(Let dst inst)
      | rematerializable inst = (wss, [])
      | otherwise = (biDisplace (foldMap operands dst) wss', instReloads <> [forget stmt])
      where
        (used, instReloads) = use (operands inst) wss
        wss' = case inst of
          Call {} -> mempty
          _ -> used

    use occs wss = (biDisplace occs wss, reloads remats missings)
      where
        missings = biliftA2 missing missing occs wss
        missing uses ws = nubOrd [var | Occ {var} <- uses, var `M.notMember` ws]

reloads :: M.Map Id (Stmt Occ Occ) -> ([Id], [Id]) -> [Stmt Id Id]
reloads remats (xs, fs) = (reload . Gpr <$> xs) <> (reload . Fpr <$> fs)
  where
    reload :: Operand c Id Id -> Stmt Id Id
    reload dst@(unwrapOp -> var) = case M.lookup var remats of
      Just stmt -> forget stmt
      Nothing -> Let (Just dst) (Reload (SpillSlot var))

biDisplace :: ([Occ], [Occ]) -> Worksets -> Worksets
biDisplace = biliftA2 (displace xabi) (displace fabi)

displace :: Abi r -> [Occ] -> Workset -> Workset
displace abi occs ws =
  M.fromList [(var, next) | Occ {var, next} <- occs, next /= Never]
    <> limit (length abi.pool - S.size vars) (M.withoutKeys ws vars)
  where
    vars = S.fromList ((.var) <$> occs)

limit :: (Ord k, Ord a) => Int -> M.Map k a -> M.Map k a
limit n = M.fromList . take n . sortOn snd . M.toList

insertSpills :: S.Set Id -> Block c Id Id -> Block c Id Id
insertSpills reloaded block@Block {xparams, fparams, body} = block {body = prologue <> concatMap after body}
  where
    spillOf :: Operand c Id Id -> [Stmt Id Id]
    spillOf op@(unwrapOp -> var) =
      [Let Nothing (Spill (SpillSlot var) op) | var `S.member` reloaded]
    prologue = foldMap (spillOf . Gpr) xparams <> foldMap (spillOf . Fpr) fparams
    after stmt@(Let dst inst) = case inst of
      Reload {} -> [stmt]
      _ -> stmt : foldMap spillOf dst
