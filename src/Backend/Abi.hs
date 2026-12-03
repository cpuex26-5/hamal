module Backend.Abi (Abi (..), xabi, fabi, reserved) where

import Backend.Asm (FReg (..), XReg (..))

data Abi r = Abi {args :: [r], ret :: r, pool :: [r], scratch :: r}

xabi :: Abi XReg
xabi =
  Abi
    { args = [A0 .. A7]
    , ret = A0
    , pool = [A0 .. A7] <> [T0 .. T2] <> [T3 .. T5] <> [S0, S1] <> [S2 .. S11]
    , scratch = T6
    }

fabi :: Abi FReg
fabi =
  Abi
    { args = [Fa0 .. Fa7]
    , ret = Fa0
    , pool = [Fa0 .. Fa7] <> [Ft0 .. Ft7] <> [Ft8 .. Ft10] <> [Fs0, Fs1] <> [Fs2 .. Fs11]
    , scratch = Ft11
    }

reserved :: [XReg]
reserved = [Zero, Ra, Sp, Gp, Tp]
