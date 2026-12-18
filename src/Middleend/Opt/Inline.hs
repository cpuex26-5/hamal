module Middleend.Opt.Inline (inlining) where

import Basic (Binder (..))
import Data.Bitraversable (bitraverse)
import Data.Bool (bool)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..), freeVars)
import Name (Fresh, Id, refresh)
import Type (Type)

type Env = M.Map Id ([Id], Exp)

inlining :: (Fresh :> es, Log :> es) => Int -> Exp -> Eff es Exp
inlining threshold = runReader @Env M.empty . go
  where
    go = \case
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> Let binder <$> go rhs <*> go body
      LetRec fb@FunBind {name, params, rhs} body -> do
        rhs' <- go rhs
        let inlinable = size rhs' <= threshold && name `S.notMember` freeVars rhs'
        body' <- local (bool id (M.insert name ((.name) <$> params, rhs')) inlinable) (go body)
        pure $ LetRec fb {rhs = rhs'} body'
      LetJoin fb@FunBind {rhs} body -> do
        rhs' <- go rhs
        LetJoin fb {rhs = rhs'} <$> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body
      e@(App fun args) ->
        asks (M.lookup fun) >>= \case
          Nothing -> pure e
          Just (params, rhs) -> do
            logMsg $ "inlining: " <> show fun
            rename (M.fromList (zip params args)) rhs

    size :: Exp -> Int
    size = \case
      (Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}) -> 1
      If _ thn els -> size thn + size els + 1
      Let _ rhs body -> size rhs + size body + 1
      LetRec FunBind {rhs} body -> size rhs + size body + 1
      LetJoin FunBind {rhs} body -> size rhs + size body + 1
      LetTuple _ _ body -> size body + 1

rename :: (Fresh :> es) => M.Map Id Id -> Exp -> Eff es Exp
rename env = \case
  e@(Unit; Bool {}; Int {}; Float {}) -> pure e
  Var x -> pure $ Var (sub x)
  PrimOp op -> pure $ PrimOp (sub <$> op)
  App fun args -> pure $ App (sub fun) (sub <$> args)
  Jump join args -> pure $ Jump (sub join) (sub <$> args)
  If cnd thn els -> If (sub cnd) <$> rename env thn <*> rename env els
  Let Binder {name, ty} rhs body -> do
    rhs' <- rename env rhs
    (name', env') <- bind env name
    Let (Binder name' ty) rhs' <$> rename env' body
  LetRec FunBind {name, params, rhs, ret} body -> do
    (name', env') <- bind env name
    (params', env'') <- binds env' params
    rhs' <- rename env'' rhs
    LetRec FunBind {name = name', params = params', ret, rhs = rhs'} <$> rename env' body
  LetJoin FunBind {name, params, rhs, ret} body -> do
    (name', env') <- bind env name
    (params', env'') <- binds env' params
    rhs' <- rename env'' rhs
    LetJoin FunBind {name = name', params = params', ret, rhs = rhs'} <$> rename env' body
  LetTuple binders rhs body -> do
    (binders', env') <- binds env binders
    LetTuple binders' (sub rhs) <$> rename env' body
  where
    sub x = M.findWithDefault x x env

bind :: (Fresh :> es) => M.Map Id Id -> Id -> Eff es (Id, M.Map Id Id)
bind env name = do
  name' <- refresh name
  pure (name', M.insert name name' env)

binds :: (Fresh :> es) => M.Map Id Id -> [Binder Id Type] -> Eff es ([Binder Id Type], M.Map Id Id)
binds env bs = do
  bs' <- traverse (bitraverse refresh pure) bs
  pure (bs', M.fromList (zip ((.name) <$> bs) ((.name) <$> bs')) <> env)
