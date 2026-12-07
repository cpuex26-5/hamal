module Backend.Spill (spill) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), operands, unwrapOp)
import Backend.Liveness (NextUse (..), Occ (..), annotate)
import Data.Bifunctor (Bifunctor, bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumM)
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, gets, modify)
import Name (Fresh, Id, refresh)

spill :: (Fresh :> es) => Program Id Id -> Eff es (Program Id Id)
spill Program {heapBase, fundefs, main} = Program heapBase <$> traverse spillFun fundefs <*> spillFun main

spillFun :: (Fresh :> es) => FunDef Id Id -> Eff es (FunDef Id Id)
spillFun fb = case annotate fb of
  FunDef {label, ret, entry, blocks} ->
    FunDef label ret entry <$> do
      withReloads <- traverse insertReloads blocks
      let reloaded = foldMap reloadedVars withReloads
      pure $ M.map (insertSpills reloaded) withReloads
  where
    reloadedVars Block {body} = S.fromList [s | Let _ (Reload (SpillSlot s)) <- body]

type Workset = M.Map Id NextUse

type CurrentDef = M.Map Id Id

insertReloads :: (Fresh :> es) => Block c Occ Occ -> Eff es (Block c Id Id)
insertReloads Block {xparams, fparams, body, term} = evalState @CurrentDef M.empty do
  let paramWss = displaceBoth (xparams, fparams) (M.empty, M.empty)
  (bodyWss, body') <- mapAccumM step paramWss body
  suffix <- reloadAll (operands term) bodyWss
  term' <- renameAll term
  pure $
    Block
      ((.var) <$> xparams)
      ((.var) <$> fparams)
      (concat body' <> suffix)
      term'
  where
    step wss (Let dst inst) = do
      pre <- reloadAll (operands inst) wss
      inst' <- renameAll inst
      let used = displaceBoth (operands inst) wss
          live = case inst of
            Call {} -> (M.empty, M.empty)
            _ -> used
      pure
        ( displaceBoth (foldMap operands dst) live
        , pre <> [Let (bimap (.var) (.var) <$> dst) inst']
        )
    displaceBoth (xuses, fuses) (xws, fws) =
      ( displace (length xabi.pool) xuses xws
      , displace (length fabi.pool) fuses fws
      )

reloadAll :: (State CurrentDef :> es, Fresh :> es) => ([Occ], [Occ]) -> (Workset, Workset) -> Eff es [Stmt Id Id]
reloadAll (xuses, fuses) (xws, fws) =
  (<>)
    <$> traverse (reload Gpr) (absent xuses xws)
    <*> traverse (reload Fpr) (absent fuses fws)
  where
    absent uses ws = nubOrd [var | Occ {var} <- uses, var `M.notMember` ws]
    reload op var = do
      var' <- refresh var
      modify (M.insert var var')
      pure $ Let (Just (op var')) (Reload (SpillSlot var))

renameAll :: (State CurrentDef :> es, Bifunctor p) => p Occ Occ -> Eff es (p Id Id)
renameAll p = gets \cur -> bimap (current cur) (current cur) p
  where
    current cur Occ {var} = M.findWithDefault var var cur

displace :: Int -> [Occ] -> Workset -> Workset
displace k occs ws =
  M.fromList [(var, next) | Occ {var, next = next@(At {}; LiveOut)} <- occs]
    <> limit (k - S.size vars) (M.withoutKeys ws vars)
  where
    vars = S.fromList ((.var) <$> occs)
    limit n = M.fromList . take n . sortOn snd . M.toList

insertSpills :: S.Set Id -> Block c Id Id -> Block c Id Id
insertSpills reloaded Block {xparams, fparams, body, term} = Block xparams fparams (prologue <> concatMap after body) term
  where
    spillOf :: Operand c Id Id -> [Stmt Id Id]
    spillOf op =
      [ Let Nothing (Spill (SpillSlot var) op)
      | let var = unwrapOp op
      , var `S.member` reloaded
      ]
    prologue = foldMap (spillOf . Gpr) xparams <> foldMap (spillOf . Fpr) fparams
    after stmt@(Let dst _) = stmt : foldMap spillOf dst
