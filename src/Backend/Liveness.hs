module Backend.Liveness (NextUse (..), Occ (..), liveIns, liveOut, annotateBlock, annotate) where

import Backend.Asm (Block (..), BlockId, FunDef (..), Stmt (..), unwrapOp)
import Backend.Cfg (defsOf, successors, upwardExposed)
import Data.Bifoldable (biList)
import Data.Bifunctor (bimap)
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

liveIns :: (Ord v) => M.Map BlockId (Block c v v) -> M.Map BlockId (S.Set v)
liveIns blocks = fixpoint step (S.empty <$ blocks)
  where
    step ins = M.map (\block -> upwardExposed block <> (liveOut ins block S.\\ S.fromList (defsOf block))) blocks

liveOut :: (Ord v) => M.Map BlockId (S.Set v) -> Block c x f -> S.Set v
liveOut lins block = foldMap (lins M.!) (successors block)

annotateBlock :: S.Set Id -> Block c Id Id -> Block c Occ Occ
annotateBlock lout Block {xparams, fparams, body, term} = Block xparams' fparams' body' term'
  where
    occ m var = Occ var (M.findWithDefault Never var m)
    useAt i vars m = foldr (\v -> M.insert v (At i)) m vars

    mOut = M.fromSet (const LiveOut) lout
    term' = bimap (occ mOut) (occ mOut) term
    mTerm = useAt (length body) (biList term) mOut

    (mTop, body') = mapAccumR step mTerm (zip [0 ..] body)
    step m (pos, stmt@(Let dst inst)) =
      ( useAt pos (biList inst) (foldr (M.delete . unwrapOp) m dst)
      , bimap (occ m) (occ m) stmt
      )

    xparams' = occ mTop <$> xparams
    fparams' = occ mTop <$> fparams

annotate :: FunDef Id Id -> FunDef Occ Occ
annotate FunDef {label, ret, entry, blocks} = FunDef label ret entry blocks'
  where
    lins = liveIns blocks
    blocks' = M.map (\block -> annotateBlock (liveOut lins block) block) blocks
