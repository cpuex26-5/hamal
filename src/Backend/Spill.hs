module Backend.Spill (spill) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), operands, traverseFunDefs, unwrapOp)
import Backend.Cfg (predecessors, reversePostOrder)
import Backend.Liveness (NextUse (..), Occ (..), annotate, nextUseIns)
import Control.Monad (guard)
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
      lins = nextUseIns fb
      remats = foldMap (\Block {body} -> M.fromList [((.var) $ unwrapOp d, stmt) | stmt@(Let (Just d) inst) <- body, rematerializable inst]) blocks

      visit exits bid = do
        let ins = meet [M.findWithDefault mempty p exits | p <- M.findWithDefault [] bid preds]
        (block, out) <- insertReloads remats (lins M.! bid) ins (blocks M.! bid)
        pure (M.insert bid out exits, (bid, block))
      meet [] = mempty
      meet exits = foldl1' (\(x, f) (x', f') -> (agree x x', agree f f')) exits
      agree = MM.merge MM.dropMissing MM.dropMissing (MM.zipWithMaybeMatched (\_ a a' -> a <$ guard (a == a')))

      reloadedVars Block {body} = S.fromList [s | Let _ (Reload (SpillSlot s)) <- body]

rematerializable :: Inst c x f -> Bool
rematerializable = \case
  (Li {}; La {}) -> True
  FLi {} -> True
  _ -> False

type Workset = M.Map Id NextUse

type CurrentDef = M.Map Id Id

insertReloads :: (Fresh :> es) => M.Map Id (Stmt Occ Occ) -> M.Map Id NextUse -> (CurrentDef, CurrentDef) -> Block c Occ Occ -> Eff es (Block c Id Id, (CurrentDef, CurrentDef))
insertReloads remats lin (xin, fin) Block {xparams, fparams, body, term} = evalState @CurrentDef (M.intersection (xin <> fin) lin) do
  let paramWss = displaceWss (xparams, fparams) (M.intersection lin xin, M.intersection lin fin)
  (bodyWss, body') <- mapAccumM step paramWss body
  suffix <- reloadUses (operands term) bodyWss
  term' <- renameOps term
  cur <- get
  let (xws, fws) = displaceWss (operands term) bodyWss
      names = M.fromSet (\v -> M.findWithDefault v v cur) . M.keysSet
  pure
    ( Block
        ((.var) <$> xparams)
        ((.var) <$> fparams)
        (concat body' <> suffix)
        term'
    , (names xws, names fws)
    )
  where
    step wss (Let dst inst)
      | rematerializable inst = pure (wss, [])
      | otherwise = do
          pre <- reloadUses (operands inst) wss
          inst' <- renameOps inst
          let used = displaceWss (operands inst) wss
              live = case inst of
                Call {} -> (M.empty, M.empty)
                _ -> used
          pure
            ( displaceWss (foldMap operands dst) live
            , pre <> [Let (bimap (.var) (.var) <$> dst) inst']
            )
    displaceWss (xuses, fuses) (xws, fws) = (displaceWs xabi xuses xws, displaceWs fabi fuses fws)

    reloadUses :: forall es. (State CurrentDef :> es, Fresh :> es) => ([Occ], [Occ]) -> (Workset, Workset) -> Eff es [Stmt Id Id]
    reloadUses (xuses, fuses) (xws, fws) =
      (<>)
        <$> traverse (reload Gpr) (absent xuses xws)
        <*> traverse (reload Fpr) (absent fuses fws)
      where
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
