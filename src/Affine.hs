module Affine (Affine (Affine), scale, var, constant) where

import Data.Group (Abelian, Group (..))
import Data.Map.Merge.Strict qualified as MM
import Data.Map.Strict qualified as M
import Name (Id)

data Affine = MkAffine (M.Map Id Int) Int

pattern Affine :: [(Id, Int)] -> Int -> Affine
pattern Affine terms c <- MkAffine (M.toList -> terms) c

{-# COMPLETE Affine #-}

instance Semigroup Affine where
  MkAffine t k <> MkAffine t' k' = MkAffine (MM.merge MM.preserveMissing MM.preserveMissing (MM.zipWithMaybeMatched add) t t') (k + k')
    where
      add _ c c'
        | c + c' == 0 = Nothing
        | otherwise = Just (c + c')

instance Monoid Affine where mempty = MkAffine M.empty 0

instance Group Affine where
  invert = scale (-1)

instance Abelian Affine

scale :: Int -> Affine -> Affine
scale c (MkAffine t k) = MkAffine ((* c) <$> t) (c * k)

var :: Id -> Affine
var x = MkAffine (M.singleton x 1) 0

constant :: Int -> Affine
constant = MkAffine M.empty
