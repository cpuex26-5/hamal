module Backend.Color (color, colorFun) where

import Backend.Asm (Block (..), FReg, FunDef (..), Program (..), XReg)
import Backend.Liveness (Occ, annotate)
import Data.Map.Strict qualified as M
import Name (Id)

data Coloring = Coloring {xcol :: M.Map Id XReg, fcol :: M.Map Id FReg}

color :: Program Id Id -> Program (Id, XReg) (Id, FReg)
color Program {heapBase, fundefs, main} = Program heapBase (colorFun <$> fundefs) (colorFun main)

colorFun :: FunDef Id Id -> FunDef (Id, XReg) (Id, FReg)
colorFun fun = rewrite (assign (annotate fun)) fun

assign :: FunDef Occ Occ -> Coloring
assign FunDef {entry, blocks} = _

rewrite :: Coloring -> FunDef Id Id -> FunDef (Id, XReg) (Id, FReg)
rewrite coloring FunDef {label, ret, entry, blocks} = FunDef label ret entry (M.map rewriteBlock blocks)
  where
    rewriteBlock Block {xparams, fparams, body, term} = _
