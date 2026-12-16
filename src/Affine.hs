module Affine (Affine (..), scale, atom, cAtom) where

import Data.Group (Abelian, Group (..))
import Data.Map.Merge.Strict qualified as MM
import Data.Map.Strict qualified as M
import Name (Id)

data Affine = Affine {terms :: M.Map Id Int, constant :: Int}

instance Semigroup Affine where
  Affine t k <> Affine t' k' = Affine (MM.merge MM.preserveMissing MM.preserveMissing (MM.zipWithMaybeMatched add) t t') (k + k')
    where
      add _ c c'
        | c + c' == 0 = Nothing
        | otherwise = Just (c + c')

instance Monoid Affine where mempty = Affine M.empty 0

instance Group Affine where
  invert = scale (-1)

instance Abelian Affine

scale :: Int -> Affine -> Affine
scale c (Affine t k) = Affine ((* c) <$> t) (c * k)

atom :: Id -> Affine
atom x = Affine (M.singleton x 1) 0

cAtom :: Int -> Affine
cAtom = Affine M.empty
