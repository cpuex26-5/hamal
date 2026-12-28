module Middleend.Opt.Loopify (loopify) where

import Basic (Binder (..))
import Data.Bitraversable (bitraverse)
import Data.List (transpose)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Log (Log, logMsg)
import Middleend.KNormal (Exp (..), FunBind (..), foldTails, mapTails)
import Name (Fresh, refresh, refreshAnn)

loopify :: (Fresh :> es, Log :> es) => Exp -> Eff es Exp
loopify = \case
  e@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> pure e
  If cnd thn els -> If cnd <$> loopify thn <*> loopify els
  Let binder rhs body -> Let binder <$> loopify rhs <*> loopify body
  LetJoin fb body -> LetJoin <$> traverse loopify fb <*> loopify body
  LetTuple binders rhs body -> LetTuple binders rhs <$> loopify body
  LetRec fb@FunBind {name} body
    | Just varying <- varyingParams fb -> do
        logMsg $ "loopifying " <> show name
        LetRec <$> toLoop varying fb <*> loopify body
    | otherwise -> LetRec <$> traverse loopify fb <*> loopify body

varyingParams :: FunBind Exp -> Maybe [Bool]
varyingParams FunBind {name, params, rhs}
  | null funs || any (/= name) funs = Nothing
  | otherwise = Just [any (/= param) args | param : args <- transpose (((.name) <$> params) : argss)]
  where
    (funs, argss) = unzip $ foldTails (\case App fun args -> [(fun, args)]; _ -> []) rhs

toLoop :: (Fresh :> es) => [Bool] -> FunBind Exp -> Eff es (FunBind Exp)
toLoop varying fb@FunBind {name, params, rhs} = do
  join <- refreshAnn "join" name
  params' <- for (zip varying params) \(varies, param) ->
    if varies then bitraverse refresh pure param else pure param
  let select :: [a] -> [a]
      select xs = [x | (True, x) <- zip varying xs]
      jump args = Jump join (select args)
      loop = fb {name = join, params = select params, rhs = mapTails (\case App _ args -> jump args; e -> e) rhs}
  pure fb {params = params', rhs = LetJoin loop (jump ((.name) <$> params'))}
