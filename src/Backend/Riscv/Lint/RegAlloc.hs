module Backend.Riscv.Lint.RegAlloc (noBlockParams, noReservedRegs) where

import Backend.Riscv.Asm (Block (..), FReg, FunDef (..), Terminator (..), XReg (..))
import Data.Bifoldable (Bifoldable (bifoldMap))
import Data.Map.Strict qualified as M
import Lint (Lint, Violation (Violation))
import Prettyprinter (Pretty)

noBlockParams :: (Show x, Show f, Pretty x, Pretty f) => Lint (FunDef x f)
noBlockParams FunDef {blocks} =
  [Violation "block params after regalloc" (bid, xparams, fparams) | (bid, Block {xparams, fparams}) <- M.toList blocks, not (null xparams && null fparams)]
    <> [ Violation "block args after regalloc" (bid, term)
       | (bid, Block {term}) <- M.toList blocks
       , not $ case term of
           Jump _ xargs fargs -> null xargs && null fargs
           TailCall _ xargs fargs -> null xargs && null fargs
           (Br {}; Ret {}; RetUnit {}; Halt) -> True
       ]

noReservedRegs :: Lint (FunDef XReg FReg)
noReservedRegs FunDef {blocks} =
  [ Violation "reserved register" (bid, r)
  | (bid, Block {body, term}) <- M.toList blocks
  , r <- foldMap xregs body <> xregs term
  , r `elem` reserved
  ]
  where
    reserved = [Zero, Ra, Sp, Gp]
    xregs :: (Bifoldable p) => p XReg FReg -> [XReg]
    xregs = bifoldMap pure (const [])
