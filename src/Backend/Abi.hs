module Backend.Abi (xargRegs, fargRegs, xretReg, fretReg, xpool, fpool, xscratch, fscratch, reserved) where

import Backend.Asm (FReg (..), XReg (..))

xargRegs :: [XReg]
xargRegs = [A0 .. A7]

fargRegs :: [FReg]
fargRegs = [Fa0 .. Fa7]

xretReg :: XReg
xretReg = A0

fretReg :: FReg
fretReg = Fa0

xpool :: [XReg]
xpool = [A0 .. A7] <> [T0 .. T2] <> [T3 .. T5] <> [S0, S1] <> [S2 .. S11]

fpool :: [FReg]
fpool = [Fa0 .. Fa7] <> [Ft0 .. Ft7] <> [Ft8 .. Ft10] <> [Fs0, Fs1] <> [Fs2 .. Fs11]

xscratch :: XReg
xscratch = T6

fscratch :: FReg
fscratch = Ft11

reserved :: [XReg]
reserved = [Zero, Ra, Sp, Gp, Tp]
