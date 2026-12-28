module Middleend.Opt.Localize (localizeConsts) where

import Basic (Binder (..), Lit (..))
import Control.Monad (unless)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp, FunDef (..), GenExp (..), freeVars)
import Name (Fresh, Id, refresh)
import Type (typeOfLit)
import Type qualified as T

type LEnv = M.Map Id Lit

type REnv = M.Map Id Id

localizeConsts :: (Fresh :> es, Log :> es) => Exp -> Eff es Exp
localizeConsts = runReader @REnv M.empty . runReader @LEnv M.empty . go
  where
    lookupM = asks @LEnv . M.lookup
    rename x = asks @REnv (M.findWithDefault x x)
    lookupLit = \case
      Lit lit -> pure $ Just lit
      Var x -> lookupM x
      _ -> pure Nothing

    go = \case
      e@(Lit {}) -> pure e
      Var x -> Var <$> rename x
      PrimOp op -> PrimOp <$> traverse rename op
      App fun args -> App <$> rename fun <*> traverse rename args
      Jump join args -> Jump <$> rename join <*> traverse rename args
      If cnd thn els -> If <$> rename cnd <*> go thn <*> go els
      Let binder rhs body -> do
        rhs' <- go rhs
        lit <- lookupLit rhs'
        Let binder rhs' <$> maybe id (local . M.insert binder.name) lit (go body)
      LetTuple binders rhs body -> LetTuple binders <$> rename rhs <*> go body
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetRec fundef@FunDef {name, rhs} body -> do
        let fv = toList $ freeVars rhs
        values <- traverse lookupM fv
        refreshes <- traverse refresh fv
        let remating = catMaybes $ zipWith3 (\old new lit -> (old,new,) <$> lit) fv refreshes values
            renaming = [(old, new) | (old, new, _) <- remating]
        rhs' <- local @REnv (M.fromList renaming <>) (go rhs)
        let rhs'' =
              foldr
                (\(n, lit) k -> Let (Binder n (T.Type (typeOfLit lit))) (Lit lit) k)
                rhs'
                [(new, value) | (_, new, value) <- remating]
        unless (null renaming) . logMsg $
          "rematerializing in " <> show name <> ": " <> show renaming
        LetRec fundef {rhs = rhs''} <$> go body
