module Backend.Spill (spill) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), operands, traverseFunDefs, unwrapOp)
import Backend.Cfg (predecessors, reversePostOrder)
import Backend.Liveness (NextUse (..), Occ (..), annotate, nextUseIns)
import Control.Monad (guard)
import Data.Biapplicative (biliftA2)
import Data.Bifunctor (Bifunctor, bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.List (foldl1', sortOn)
import Data.Map.Merge.Strict qualified as MM
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumM)
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, get, gets, modify)
import Name (Fresh, Id, refresh)

spill :: (Fresh :> es) => Program Id Id -> Eff es (Program Id Id)
spill = traverseFunDefs spillFun

spillFun :: (Fresh :> es) => FunDef Id Id -> Eff es (FunDef Id Id)
spillFun fb = case annotate fb of
  FunDef {label, ret, entry, blocks} -> do
    (_, visited) <- mapAccumM visit M.empty (reversePostOrder entry blocks)
    let withReloads = M.fromList visited
        reloaded = foldMap reloadedVars withReloads
        blocks' = M.map (insertSpills reloaded) withReloads
    pure (FunDef label ret entry blocks')
    where
      preds = predecessors blocks
      nextIns = nextUseIns fb
      remats = foldMap (\Block {body} -> M.fromList [((.var) $ unwrapOp d, stmt) | stmt@(Let (Just d) inst) <- body, rematerializable inst]) blocks

      visit exits bid = evalState @CurrentDef (uncurry (<>) regs) do
        (block, exit) <- insertReloads remats inWss (blocks M.! bid)
        pure (M.insert bid exit exits, (bid, block))
        where
          regs = meet [M.findWithDefault mempty p exits | p <- M.findWithDefault [] bid preds]
          inWss = biliftA2 M.intersection M.intersection (nextIns M.! bid) regs
      meet [] = mempty
      meet exits = foldl1' (biliftA2 agree agree) exits
      agree = MM.merge MM.dropMissing MM.dropMissing (MM.zipWithMaybeMatched (\_ a a' -> a <$ guard (a == a')))

      reloadedVars Block {body} = S.fromList [s | Let _ (Reload (SpillSlot s)) <- body]

rematerializable :: Inst c x f -> Bool
rematerializable = \case
  (Li {}; La {}) -> True
  FLi {} -> True
  _ -> False

type Workset = M.Map Id NextUse

type CurrentDef = M.Map Id Id

insertReloads :: (Fresh :> es, State CurrentDef :> es) => M.Map Id (Stmt Occ Occ) -> (Workset, Workset) -> Block c Occ Occ -> Eff es (Block c Id Id, (CurrentDef, CurrentDef))
insertReloads remats inWss Block {xparams, fparams, body, term} = do
  let paramWss = biDisplace (xparams, fparams) inWss
  (bodyWss, body') <- mapAccumM step paramWss body
  suffix <- reloadUses (operands term) bodyWss
  term' <- renameOps term
  cur <- get
  let termWss = biDisplace (operands term) bodyWss
      names = M.fromSet (\v -> M.findWithDefault v v cur) . M.keysSet
  pure
    ( Block ((.var) <$> xparams) ((.var) <$> fparams) (concat body' <> suffix) term'
    , bimap names names termWss
    )
  where
    step wss (Let dst inst)
      | rematerializable inst = pure (wss, [])
      | otherwise = do
          pre <- reloadUses (operands inst) wss
          inst' <- renameOps inst
          let used = biDisplace (operands inst) wss
              live = case inst of
                Call {} -> mempty
                _ -> used
          pure
            ( biDisplace (foldMap operands dst) live
            , pre <> [Let (bimap (.var) (.var) <$> dst) inst']
            )
    biDisplace = biliftA2 (displaceWs xabi) (displaceWs fabi)

    reloadUses :: forall es. (State CurrentDef :> es, Fresh :> es) => ([Occ], [Occ]) -> (Workset, Workset) -> Eff es [Stmt Id Id]
    reloadUses biUses biWs = (<>) <$> traverse (reload Gpr) xs <*> traverse (reload Fpr) fs
      where
        (xs, fs) = biliftA2 absent absent biUses biWs
        absent uses ws = nubOrd [var | Occ {var} <- uses, var `M.notMember` ws]
        reload :: (Id -> Operand c Id Id) -> Id -> Eff es (Stmt Id Id)
        reload op var = do
          var' <- refresh var
          modify (M.insert var var')
          case M.lookup var remats of
            Nothing -> pure $ Let (Just (op var')) (Reload (SpillSlot var))
            Just stmt -> renameOps stmt

renameOps :: (State CurrentDef :> es, Bifunctor p) => p Occ Occ -> Eff es (p Id Id)
renameOps p = gets \cur -> bimap (current cur) (current cur) p
  where
    current cur Occ {var} = M.findWithDefault var var cur

displaceWs :: Abi r -> [Occ] -> Workset -> Workset
displaceWs abi occs ws =
  M.fromList [(var, next) | Occ {var, next = next@(At {}; LiveOut)} <- occs]
    <> limit (length abi.pool - S.size vars) (M.withoutKeys ws vars)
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
