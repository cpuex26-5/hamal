module Middleend.Opt.Rematerialize (constRemat) where

import Basic (Binder (..), Lit (..))
import Control.Monad (unless)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..), freeVars)
import Name (Fresh, Id, refresh)
import Type (typeOfLit)
import Type qualified as T

type LEnv = M.Map Id Lit

type REnv = M.Map Id Id

constRemat :: (Fresh :> es, Log :> es) => Exp -> Eff es Exp
constRemat = runReader @REnv M.empty . runReader @LEnv M.empty . go
  where
    lookupM = asks @LEnv . M.lookup
    rename x = asks @REnv (M.findWithDefault x x)
    valueOf = \case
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
        valueM <- valueOf rhs'
        Let binder rhs' <$> maybe id (local . M.insert binder.name) valueM (go body)
      LetTuple binders rhs body -> LetTuple binders <$> rename rhs <*> go body
      LetJoin fb body -> LetJoin <$> traverse go fb <*> go body
      LetRec fb@FunBind {rhs} body -> do
        let fv = toList $ freeVars fb.rhs
        values <- traverse lookupM fv
        refreshes <- traverse refresh fv
        let remating = catMaybes $ zipWith3 (\old new mv -> (old,new,) <$> mv) fv refreshes values
            renaming = [(old, new) | (old, new, _) <- remating]
        rhs' <- local @REnv (M.fromList renaming <>) (go rhs)
        let rhs'' =
              foldr
                (\(name, lit) k -> Let (Binder name (T.Type (typeOfLit lit))) (Lit lit) k)
                rhs'
                [(new, value) | (_, new, value) <- remating]
        unless (null renaming) . logMsg $
          "rematerializing in " <> show fb.name <> ": " <> show renaming
        LetRec fb {rhs = rhs''} <$> go body
