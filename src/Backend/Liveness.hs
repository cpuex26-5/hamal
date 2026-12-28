module Backend.Liveness (NextUse (..), Occ (..), liveIns, liveOut, forget, annotateBlock, annotate, nextUseIns) where

import Backend.Asm (Block (..), BlockId, FunDef (..), Stmt (..), mapBlocks, unwrapOp)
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

liveIns :: (Ord x, Ord f) => M.Map BlockId (Block c x f) -> M.Map BlockId (S.Set x, S.Set f)
liveIns blocks = M.map split $ fixpoint step (S.empty <$ tagged)
  where
    tagged = M.map (bimap Left Right) blocks
    step lins = M.map (\block -> upwardExposedUses block <> liveOut lins block S.\\ S.fromList (definitions block)) tagged
    split = bimap S.fromList S.fromList . partitionEithers . S.toList

liveOut :: (Monoid m) => M.Map BlockId m -> Block c x f -> m
liveOut lins block = foldMap (lins M.!) (successors block)

forget :: (Bifunctor p) => p Occ Occ -> p Id Id
forget = bimap (.var) (.var)

annotate :: FunDef Id Id -> FunDef Occ Occ
annotate fundef@FunDef {blocks} = mapBlocks (\block -> annotateBlock (liveOut lins block) block) fundef
  where
    lins = liveIns blocks

annotateBlock :: (S.Set Id, S.Set Id) -> Block c Id Id -> Block c Occ Occ
annotateBlock (xout, fout) Block {xparams, fparams, body, term} = Block (occ nextIn <$> xparams) (occ nextIn <$> fparams) body' (biocc nextOut term)
  where
    nextOut = M.fromSet (const LiveOut) (xout <> fout)
    (nextIn, body') = mapAccumR step (useAt (length body) term nextOut) (zip [0 ..] body)
    step nexts (pos, stmt@(Let dst inst)) =
      ( useAt pos inst (foldr (M.delete . unwrapOp) nexts dst)
      , biocc nexts stmt
      )

    occ nexts var = Occ var (M.findWithDefault Never var nexts)
    biocc nexts = bimap (occ nexts) (occ nexts)
    useAt i vars nexts = foldr (\v -> M.insert v (At i)) nexts (biList vars)

nextUseIns :: FunDef Id Id -> M.Map BlockId (M.Map Id NextUse, M.Map Id NextUse)
nextUseIns FunDef {blocks} = M.intersectionWith nextUseIn lins blocks
  where
    lins = liveIns blocks
    nextUseIn (xins, fins) block = (toMap xparams, toMap fparams)
      where
        Block {xparams, fparams} = annotateBlock (liveOut lins block) block {xparams = S.toList xins, fparams = S.toList fins}
        toMap occs = M.fromList [(var, next) | Occ {var, next} <- occs]
