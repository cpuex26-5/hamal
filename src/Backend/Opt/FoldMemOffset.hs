module Backend.Opt.FoldMemOffset (foldMemOffset) where

import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program, RegClass (..), Stmt (..), mapBlocks, mapFunDefs)
import Data.Bifunctor (second)
import Data.Bits (shiftL)
import Data.Map.Strict qualified as M
import Name (Id)

foldMemOffset :: Program Id Id -> Program Id Id
foldMemOffset = mapFunDefs \fundef@FunDef {blocks} ->
  let defs =
        M.fromList
          [ (dst, inst)
          | (_, Block {body}) <- M.toList blocks
          , Let (Just (Gpr dst)) inst <- body
          ]
   in mapBlocks (\block -> block {body = foldStmt defs <$> block.body}) fundef

foldStmt :: M.Map Id (Inst GPR Id Id) -> Stmt Id Id -> Stmt Id Id
foldStmt defs (Let dst inst) = Let dst case inst of
  Lw offset (resolve -> (base, n)) -> Lw (offset + n) base
  FLw offset (resolve -> (base, n)) -> FLw (offset + n) base
  Store src offset (resolve -> (base, n)) -> Store src (offset + n) base
  _ -> inst
  where
    resolve x = case M.lookup x defs of
      Just (Addi y n) -> second (+ n) (resolve y)
      Just (Add y z)
        | Just n <- constOf y -> second (+ n) (resolve z)
        | Just n <- constOf z -> second (+ n) (resolve y)
      _ -> (x, 0)
    constOf x =
      M.lookup x defs >>= \case
        Li n -> Just n
        Slli y shamt -> (`shiftL` shamt) <$> constOf y
        _ -> Nothing
