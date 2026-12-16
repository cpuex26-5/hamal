module Backend.Opt.FuseCmpBranch (fuseCmpBranch) where

import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program, RegClass (..), Stmt (..), Terminator (..), mapBlocks, mapFunDefs)
import Basic (Rel (..), negateRel)
import Data.Map.Strict qualified as M
import Imm (SImm (..))
import Name (Id)

fuseCmpBranch :: Program Id Id -> Program Id Id
fuseCmpBranch = mapFunDefs \fundef@FunDef {blocks} ->
  let defs =
        M.fromList
          [ (dst, inst)
          | (_, Block {body}) <- M.toList blocks
          , Let (Just (Gpr dst)) inst <- body
          ]
   in mapBlocks (\block -> block {term = foldTerm defs block.term}) fundef

data Cmp where
  Cmp :: Rel -> Operand c Id Id -> Operand c Id Id -> Cmp

foldTerm :: M.Map Id (Inst GPR Id Id) -> Terminator r Id Id -> Terminator r Id Id
foldTerm defs term = case term of
  Br Neq (Gpr cmp) (Gpr zero) thn els
    | Just (Li 0) <- M.lookup zero defs
    , Just (Cmp rel lhs rhs) <- cmpOf cmp ->
        Br rel lhs rhs thn els
  _ -> term
  where
    cmpOf cmp =
      M.lookup cmp defs >>= \case
        Seqz x | Just (Xor lhs rhs) <- M.lookup x defs -> Just (Cmp Eq (Gpr lhs) (Gpr rhs))
        Snez x | Just (Xor lhs rhs) <- M.lookup x defs -> Just (Cmp Neq (Gpr lhs) (Gpr rhs))
        Slt lhs rhs -> Just (Cmp Lt (Gpr lhs) (Gpr rhs))
        Feq lhs rhs -> Just (Cmp Eq (Fpr lhs) (Fpr rhs))
        Flt lhs rhs -> Just (Cmp Lt (Fpr lhs) (Fpr rhs))
        Fle lhs rhs -> Just (Cmp Le (Fpr lhs) (Fpr rhs))
        Xori c (SImm 1) -> negateCmp <$> cmpOf c
        _ -> Nothing
    negateCmp (Cmp rel lhs rhs) = Cmp (negateRel rel) lhs rhs
