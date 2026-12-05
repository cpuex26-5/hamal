module Backend.Lint.RegAlloc (noBlockParams, noReservedRegs, callingConvention) where

import Backend.Abi (Abi (..), fabi, reserved, xabi)
import Backend.Asm (Block (..), FReg, FunDef (..), Inst (..), Operand (..), Stmt (..), Terminator (..), XReg (..))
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
    xregs :: (Bifoldable p) => p XReg FReg -> [XReg]
    xregs = bifoldMap pure (const [])

callingConvention :: Lint (FunDef XReg FReg)
callingConvention FunDef {entry, blocks} =
  [ Violation "invalid entry parameters" (xparams, fparams)
  | Block {xparams, fparams} <- pure (blocks M.! entry)
  , take (length xparams) xabi.args /= xparams || take (length fparams) fabi.args /= fparams
  ]
    <> [ Violation "invalid arguments" (bid, term)
       | (bid, Block {term = term@(Jump _ xargs fargs)}) <- M.toList blocks
       , take (length xargs) xabi.args /= xargs || take (length fargs) fabi.args /= fargs
       ]
    <> [ Violation "invalid arguments" (bid, body)
       | (bid, Block {body}) <- M.toList blocks
       , Let _ (Call _ xargs fargs) <- body
       , take (length xargs) xabi.args /= xargs || take (length fargs) fabi.args /= fargs
       ]
    <> [ Violation "invalid return" (bid, term)
       | (bid, Block {term = term@(Ret r)}) <- M.toList blocks
       , case r of
           Gpr x -> x /= xabi.ret
           Fpr f -> f /= fabi.ret
       ]
