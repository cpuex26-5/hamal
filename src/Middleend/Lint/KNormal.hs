module Middleend.Lint.KNormal (assocNormal, betaNormal, uniqueBinding, wellScoped, joinScoped) where

import Basic (Binder (..))
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Lint (Lint, Violation (Violation))
import Middleend.KNormal (Exp (..), FunBind (..), funType)

universe :: Exp -> [Exp]
universe e =
  e : case e of
    (Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}) -> []
    If _ thn els -> universe thn <> universe els
    Let _ rhs body -> universe rhs <> universe body
    LetRec FunBind {rhs} body -> universe rhs <> universe body
    LetJoin FunBind {rhs} body -> universe rhs <> universe body
    LetTuple _ _ body -> universe body

assocNormal :: Lint Exp
assocNormal e = [Violation "let in rhs" b.name | Let b (Let {}; LetRec {}; LetTuple {}) _ <- universe e]

betaNormal :: Lint Exp
betaNormal e = [Violation "let-bound var" b.name | Let b (Var _) _ <- universe e]

uniqueBinding :: Lint Exp
uniqueBinding e = [Violation "rebound" u | (u, n) <- M.toList counts, n > (1 :: Int)]
  where
    counts = M.fromListWith (+) [(b, 1) | b <- foldMap binders (universe e)]
    binders = \case
      (Unit; Bool {}; Int {}; Float {}; Var {}; PrimOp {}; App {}; Jump {}; If {}) -> []
      Let b _ _ -> [b]
      LetRec fb@FunBind {name, params} _ -> Binder name (funType fb) : params
      LetJoin fb@FunBind {name, params} _ -> Binder name (funType fb) : params
      LetTuple bs _ _ -> bs

wellScoped :: Lint Exp
wellScoped = go S.empty
  where
    unbound env x = [Violation "unbound" x | not (x `S.member` env)]
    go env = \case
      (Unit; Bool {}; Int {}; Float {}) -> []
      Var x -> unbound env x
      PrimOp op -> concatMap (toList . unbound env) op
      App fun args -> concatMap (unbound env) (fun : args)
      Jump join args -> concatMap (unbound env) (join : args)
      If cnd thn els -> unbound env cnd <> go env thn <> go env els
      Let Binder {name} rhs body -> go env rhs <> go (S.insert name env) body
      LetRec FunBind {name, params, rhs} body -> go (S.fromList (name : ((.name) <$> params)) <> env) rhs <> go (S.insert name env) body
      LetJoin FunBind {name, params, rhs} body -> go (S.fromList (name : ((.name) <$> params)) <> env) rhs <> go (S.insert name env) body
      LetTuple binders rhs body -> unbound env rhs <> go (S.fromList [name | Binder {name} <- binders] <> env) body

joinScoped :: Lint Exp
joinScoped = go S.empty
  where
    go joins = \case
      (Unit; Bool {}; Int {}; Float {}) -> []
      Var x -> asValue [x]
      PrimOp op -> asValue (toList op)
      App fun args -> asValue (fun : args)
      jump@(Jump join args) -> asValue args <> [Violation "jump out of scope" jump | join `S.notMember` joins]
      If cnd thn els -> asValue [cnd] <> go joins thn <> go joins els
      Let _ rhs body -> go joins rhs <> go joins body
      LetRec FunBind {rhs} body -> go S.empty rhs <> go joins body
      LetJoin FunBind {name, rhs} body ->
        go joins' rhs <> go joins' body
        where
          joins' = S.insert name joins
      LetTuple _ x body -> asValue [x] <> go joins body
      where
        asValue xs = [Violation "join as value" x | x <- xs, x `S.member` joins]
