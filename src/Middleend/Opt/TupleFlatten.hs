module Middleend.Opt.TupleFlatten (flattenArgs) where

import Basic (Binder (..), PrimOp (..))
import Control.Monad (when, zipWithM)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, asks, local, runReader)
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..))
import Name (Fresh, Id, refresh)
import Type qualified as T

unknownFun :: Exp -> S.Set Id
unknownFun = go S.empty
  where
    go env = \case
      (Unit; Bool {}; Int {}; Float {}) -> S.empty
      Var var -> S.singleton var
      PrimOp op -> S.fromList (toList op)
      App _ args -> S.fromList $ filter (`S.member` env) args
      Jump _ args -> S.fromList $ filter (`S.member` env) args
      If _ els thn -> go env els <> go env thn
      Let _ rhs body -> go env rhs <> go env body
      LetRec FunBind {name, rhs} body -> go (S.insert name env) rhs <> go (S.insert name env) body
      LetJoin FunBind {rhs} body -> go env rhs <> go env body
      LetTuple _ _ body -> go env body

data Split = Keep | Spread [T.Type]

type Env = M.Map Id [Split]

spread :: (Fresh :> es) => Id -> Split -> Eff es (Maybe [Binder Id T.Type])
spread name = \case
  Keep -> pure Nothing
  Spread tys -> Just <$> traverse (\ty -> Binder <$> refresh name <*> pure ty) tys

flattenArgs :: (Log :> es, Fresh :> es) => Exp -> Eff es Exp
flattenArgs expr = runReader @Env M.empty (go expr)
  where
    unknowns = unknownFun expr
    go :: (Log :> es, Fresh :> es, Reader Env :> es) => Exp -> Eff es Exp
    go = \case
      e@(Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; Jump {}) -> pure e
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> Let binder <$> go rhs <*> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body
      LetJoin fb body -> LetJoin <$> traverse go fb <*> go body
      LetRec fb body | fb.name `S.member` unknowns -> LetRec fb <$> go body
      LetRec FunBind {name, params, ret, rhs} body -> do
        let ps = genPos <$> params
        ms <- zipWithM (\param -> spread param.name) params ps
        let params' = concat $ zipWith (\param -> fromMaybe [param]) params ms
        when (any (\case Keep -> False; Spread {} -> True) ps)
          $ logMsg
          $ "spreading " <> show name <> ": " <> show params <> " -> " <> show params'
        rhs' <- local (M.insert name ps) (go rhs)
        body' <- local (M.insert name ps) (go body)
        let prologued = foldr insertLet rhs' (zip params ms)
        pure $ LetRec FunBind {name, params = params', ret, rhs = prologued} body'
        where
          insertLet (param, m) k = maybe k (\binders -> Let param (PrimOp $ Tuple $ (.name) <$> binders) k) m
          genPos Binder {ty} = case ty of
            T.Type (T.Tuple tys) -> Spread (T.Type <$> tys)
            _ -> Keep
      e@(App fun args) ->
        asks @Env (M.lookup fun) >>= maybe (pure e) \ps -> do
          ms <- zipWithM spread args ps
          let args' = concat $ zipWith (\arg -> maybe [arg] (fmap (.name))) args ms
          pure $
            foldr
              (\(arg, m) k -> maybe k (\binders -> LetTuple binders arg k) m)
              (App fun args')
              (zip args ms)
