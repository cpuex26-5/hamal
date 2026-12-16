{-# LANGUAGE RequiredTypeArguments #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Imm (SImm (SImm), UImm (UImm), simm, uimm, slit, ulit) where

import Buildable (Buildable (..))
import Data.ByteString.Builder qualified as BB
import Data.Int (Int32)
import Data.Proxy (Proxy (..))
import GHC.TypeNats (KnownNat, Nat, natVal, type (+), type (-), type (<=), type (^))
import Prettyprinter (Pretty (pretty))

newtype SImm (n :: Nat) = MkSImm Int32
  deriving newtype (Show, Eq, Ord)

newtype UImm (n :: Nat) = MkUImm Int32
  deriving newtype (Show, Eq, Ord)

pattern SImm :: Int32 -> SImm n
pattern SImm v <- MkSImm v

{-# COMPLETE SImm #-}

pattern UImm :: Int32 -> UImm n
pattern UImm v <- MkUImm v

{-# COMPLETE UImm #-}

width :: forall n -> (KnownNat n) => Integer
width n = toInteger (natVal (Proxy @n))

simm :: forall n a. (KnownNat n, 1 <= n, n <= 32, Integral a) => a -> Maybe (SImm n)
simm imm
  | -bound <= v && v < bound = Just (MkSImm (fromIntegral imm))
  | otherwise = Nothing
  where
    v = toInteger imm
    bound = 2 ^ (width n - 1)

uimm :: forall n a. (KnownNat n, n <= 31, Integral a) => a -> Maybe (UImm n)
uimm imm
  | 0 <= v && v < 2 ^ width n = Just (MkUImm (fromIntegral imm))
  | otherwise = Nothing
  where
    v = toInteger imm

slit :: forall v -> forall n. (KnownNat v, 1 <= n, n <= 32, v + 1 <= 2 ^ (n - 1)) => SImm n
slit v = MkSImm (fromIntegral (natVal (Proxy @v)))

ulit :: forall v -> forall n. (KnownNat v, n <= 31, v + 1 <= 2 ^ n) => UImm n
ulit v = MkUImm (fromIntegral (natVal (Proxy @v)))

instance Buildable (SImm n) where
  build (SImm imm) = BB.intDec (fromIntegral imm)

instance Buildable (UImm n) where
  build (UImm imm) = BB.intDec (fromIntegral imm)

instance Pretty (SImm n) where
  pretty (SImm imm) = pretty imm

instance Pretty (UImm n) where
  pretty (UImm imm) = pretty imm
