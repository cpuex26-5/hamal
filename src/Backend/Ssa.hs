module Backend.Ssa (reconstruct, Orig (..)) where

import Backend.Asm (Block (..), FunDef (..), Program, Stmt (..), Terminator (..), traverseFunDefs)
import Backend.Cfg (dominanceFrontiers, dominatorTree)
import Backend.Liveness (Liveness (..), definitions, liveness)
import Data.Bifunctor (bimap)
import Data.Bitraversable (Bitraversable (bitraverse))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (for)
import Data.Tree (Tree (..))
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (gets, modify, runState)
import Fixpoint (fixpoint)
import Name (Fresh, Id, refresh)
import Prettyprinter (Pretty)

newtype Orig = Orig Id
  deriving newtype (Show, Eq, Ord, Pretty)

reconstruct :: (Fresh :> es) => Program Orig Orig -> Eff es (Program Id Id)
reconstruct = traverseFunDefs (rename . insertParams)

-- | phi-insertion for block parameters
insertParams :: FunDef Orig Orig -> FunDef Orig Orig
insertParams FunDef {label, ret, entry, blocks} = FunDef label ret entry (M.mapWithKey insert blocks)
  where
    insert bid Block {xparams, fparams, body, term} = Block (xparams <> xin) (fparams <> fin) body term'
      where
        (xin, fin) = blockParams M.! bid
        term' = case term of
          Jump join xargs fargs -> Jump join (xargs <> xout) (fargs <> fout)
            where
              (xout, fout) = blockParams M.! join
          _ -> term

    Liveness {liveIns} = liveness blocks
    frontiers = dominanceFrontiers (dominatorTree entry blocks)
    origins = M.fromListWith (<>) [(orig, S.singleton bid) | (bid, block) <- M.toList blocks, orig <- definitions block]
    joins = M.map (\os -> fixpoint (\js -> foldMap (frontiers M.!) (os <> js)) S.empty) origins
    blockParams =
      M.mapWithKey
        ( \bid ->
            let here = S.toList . S.filter (\orig -> bid `S.member` (joins M.! orig))
             in bimap here here
        )
        liveIns

type Env = M.Map Orig Id

rename :: (Fresh :> es) => FunDef Orig Orig -> Eff es (FunDef Id Id)
rename FunDef {label, ret, entry, blocks} = FunDef label ret entry <$> go M.empty (dominatorTree entry blocks)
  where
    go env (Node (bid, block) children) = do
      (block', env') <- runState @Env env (renameBlock block)
      M.insert bid block' . M.unions <$> traverse (go env') children

    lookupDef orig@(Orig var) = gets (M.findWithDefault var orig)

    define orig@(Orig var)
      | orig `S.member` redefined = do
          var' <- refresh var
          modify (M.insert orig var')
          pure var'
      | otherwise = pure var
    redefined =
      M.keysSet
        $ M.filter (> 1)
        $ M.fromListWith (+)
        $ (,1 :: Int) <$> foldMap definitions blocks

    renameBlock Block {xparams, fparams, body, term} = do
      xparams' <- traverse define xparams
      fparams' <- traverse define fparams
      body' <- for body \(Let dst inst) -> do
        inst' <- bitraverse lookupDef lookupDef inst
        dst' <- traverse (bitraverse define define) dst
        pure $ Let dst' inst'
      term' <- bitraverse lookupDef lookupDef term
      pure $ Block xparams' fparams' body' term'
