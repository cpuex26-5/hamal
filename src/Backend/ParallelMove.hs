module Backend.ParallelMove (sequentialize) where

import Data.Foldable (find)
import Data.Map.Strict qualified as M

sequentialize :: (Ord a) => a -> M.Map a a -> [(a, a)]
sequentialize tmp = go . M.filterWithKey (/=)
  where
    go pending
      | M.null pending = []
      | Just (dst, src) <- find (\(dst, _) -> dst `notElem` pending) (M.toList pending) =
          (dst, src) : go (M.delete dst pending)
      | otherwise =
          let (dst, _) = M.findMin pending
           in (tmp, dst) : go (M.map (\src -> if src == dst then tmp else src) pending)
