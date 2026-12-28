module Backend.Liveness (NextUse (..), Occ (..), Liveness (..), liveness, forget, annotateBlock, annotateFun, nextUseIns) where

import Backend.Asm (Block (..), BlockId, FunDef (..), Stmt (..), unwrapOp)
import Backend.Cfg (definitions, successors, upwardExposedUses)
import Data.Bifoldable (biList)
import Data.Bifunctor (Bifunctor, bimap)
import Data.Either (partitionEithers)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumR)
import Fixpoint (fixpoint)
import Name (Id)
import Prettyprinter (Pretty (..))

data NextUse = At Int | LiveOut | Never
  deriving stock (Eq, Ord, Show)

instance Pretty NextUse where
  pretty = \case
    At i -> pretty i
    LiveOut -> "out"
    Never -> "never"

data Occ = Occ {var :: Id, next :: NextUse}
  deriving stock (Eq, Ord)

instance Pretty Occ where
  pretty Occ {var, next} = pretty var <> ":" <> pretty next

data Liveness x f = Liveness {liveIns, liveOuts :: M.Map BlockId (S.Set x, S.Set f)}

liveness :: (Ord x, Ord f) => M.Map BlockId (Block c x f) -> Liveness x f
liveness blocks = Liveness liveIns (M.map (liveOut liveIns) blocks)
  where
    liveIns = M.map split $ fixpoint step (S.empty <$ tagged)
      where
        tagged = M.map (bimap Left Right) blocks
        step ins = M.map (\block -> upwardExposedUses block <> liveOut ins block S.\\ S.fromList (definitions block)) tagged
        split = bimap S.fromList S.fromList . partitionEithers . S.toList

    liveOut ins block = foldMap (ins M.!) (successors block)

forget :: (Bifunctor p) => p Occ Occ -> p Id Id
forget = bimap (.var) (.var)

annotateFun :: FunDef Id Id -> FunDef Occ Occ
annotateFun FunDef {label, ret, entry, blocks} = FunDef label ret entry (M.intersectionWith annotateBlock liveOuts blocks)
  where
    Liveness {liveOuts} = liveness blocks

annotateBlock :: (S.Set Id, S.Set Id) -> Block c Id Id -> Block c Occ Occ
annotateBlock (xouts, fouts) Block {xparams, fparams, body, term} = Block (occ nextIn <$> xparams) (occ nextIn <$> fparams) body' (biocc nextOut term)
  where
    nextOut = M.fromSet (const LiveOut) (xouts <> fouts)
    (nextIn, body') = mapAccumR step (useAt (length body) term nextOut) (zip [0 ..] body)
    step nexts (pos, stmt@(Let dst inst)) =
      ( useAt pos inst (foldr (M.delete . unwrapOp) nexts dst)
      , biocc nexts stmt
      )

    occ nexts var = Occ var (M.findWithDefault Never var nexts)
    biocc nexts = bimap (occ nexts) (occ nexts)
    useAt i vars nexts = foldr (\v -> M.insert v (At i)) nexts (biList vars)

nextUseIns :: FunDef Id Id -> M.Map BlockId (M.Map Id NextUse, M.Map Id NextUse)
nextUseIns FunDef {blocks} = M.mapWithKey nextUseIn blocks
  where
    Liveness {liveIns, liveOuts} = liveness blocks
    nextUseIn bid block = (toMap xparams, toMap fparams)
      where
        (xins, fins) = liveIns M.! bid
        Block {xparams, fparams} = annotateBlock (liveOuts M.! bid) block {xparams = S.toList xins, fparams = S.toList fins}
        toMap occs = M.fromList [(var, next) | Occ {var, next} <- occs]
