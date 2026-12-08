module Backend.Lint.Color (callingConvention, consistentAssignment) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), FReg, FunDef (..), Inst (..), Operand (..), Stmt (..), Terminator (..), XReg (..), operands)
import Backend.Cfg (successors)
import Backend.Liveness (liveIns)
import Data.Bifunctor (bimap)
import Data.Either (partitionEithers)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumL)
import Data.Tuple (swap)
import Lint (Lint, Violation (Violation))
import Name (Id)

callingConvention :: Lint (FunDef XReg FReg)
callingConvention FunDef {entry, blocks} =
  [ Violation "invalid entry parameters" (xparams, fparams)
  | Block {xparams, fparams} <- pure (blocks M.! entry)
  , take (length xparams) xabi.args /= xparams || take (length fparams) fabi.args /= fparams
  ]
    <> [ Violation "invalid arguments" (bid, stmt)
       | (bid, Block {body}) <- M.toList blocks
       , stmt@(Let _ (Call _ xargs fargs)) <- body
       , take (length xargs) xabi.args /= xargs || take (length fargs) fabi.args /= fargs
       ]
    <> [ Violation "invalid arguments" (bid, stmt)
       | (bid, Block {body}) <- M.toList blocks
       , stmt@(Let (Just r) (Call {})) <- body
       , not (isRet r)
       ]
    <> [ Violation "invalid return" (bid, term)
       | (bid, Block {term = term@(Ret r)}) <- M.toList blocks
       , not (isRet r)
       ]
  where
    isRet = \case
      Gpr x -> x == xabi.ret
      Fpr f -> f == fabi.ret

consistentAssignment :: Lint (FunDef (Id, XReg) (Id, FReg))
consistentAssignment FunDef {entry, blocks} =
  [Violation "use before def" (entry, v) | v <- missing mempty (expect entry)]
    <> concatMap check (M.toList blocks)
  where
    lins = liveIns (M.map (bimap Left Right) blocks)
    expect bid = partitionEithers (S.toList (lins M.! bid))

    check (bid, block@Block {xparams, fparams, body, term}) =
      concat vss
        <> [Violation "wrong value in register" (bid, term, v) | v <- missing regs (operands term)]
        <> [Violation "live-in not in register" (target, v) | target <- successors block, v <- missing regs (across term target)]
      where
        ws = tables (expect bid <> (xparams, fparams))
        (regs, vss) = mapAccumL (step bid) ws body

    step bid regs stmt@(Let dst inst) =
      ( tables (foldMap operands dst) <> kept
      , [Violation "wrong value in register" (bid, stmt, v) | v <- missing regs (operands inst)]
      )
      where
        kept = case inst of
          Call {} -> mempty
          _ -> regs

    across term target =
      expect target <> case (term, blocks M.! target) of
        (Jump _ xargs fargs, Block {xparams, fparams}) -> (into xargs xparams, into fargs fparams)
        _ -> mempty
    into = zipWith (\(a, _) (_, r) -> (a, r))

    tables :: (Ord x, Ord f) => ([(Id, x)], [(Id, f)]) -> (M.Map x Id, M.Map f Id)
    tables = bimap (M.fromList . map swap) (M.fromList . map swap)

    missing :: (M.Map XReg Id, M.Map FReg Id) -> ([(Id, XReg)], [(Id, FReg)]) -> [Id]
    missing (xws, fws) (xs, fs) = absent xws [(v, r) | (v, r) <- xs, r /= Zero] <> absent fws fs
      where
        absent regs vrs = [v | (v, r) <- vrs, M.lookup r regs /= Just v]
