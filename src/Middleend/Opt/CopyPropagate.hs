module Middleend.Opt.CopyPropagate (copyPropagate) where

import Basic (Binder (..))
import Data.Map.Strict qualified as M
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp, GenExp (..))
import Name (Id)

type Env = M.Map Id Id

copyPropagate :: (Log :> es) => Exp -> Eff es Exp
copyPropagate = runReader @Env M.empty . go
  where
    go :: (Log :> es, Reader Env :> es) => Exp -> Eff es Exp
    go = \case
      e@(Lit {}) -> pure e
      Var ident -> Var <$> beta ident
      PrimOp op -> PrimOp <$> traverse beta op
      App fun args -> App <$> beta fun <*> traverse beta args
      Jump join args -> Jump <$> beta join <*> traverse beta args
      If cnd thn els -> If <$> beta cnd <*> go thn <*> go els
      Let binder rhs body ->
        go rhs >>= \case
          Var bound -> do
            logMsg ("beta reduction: " <> show binder.name <> " -> " <> show bound)
            local (M.insert binder.name bound) (go body)
          rhs' -> Let binder rhs' <$> go body
      LetRec fundef body -> LetRec <$> traverse go fundef <*> go body
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetTuple binders rhs body -> LetTuple binders <$> beta rhs <*> go body
      where
        beta ident = asks (M.findWithDefault ident ident)
