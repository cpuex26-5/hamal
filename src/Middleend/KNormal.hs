{-# LANGUAGE TemplateHaskell #-}

module Middleend.KNormal (FunDef (..), GenExp (..), Exp, kNormal, traverseTails, mapTails, foldTails, universe, freeVars, funType) where

import Basic (Binder (..), Lit (..), PrimOp (..))
import Control.Comonad (extract)
import Control.Comonad.Cofree (Cofree (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Data.Bifunctor.TH (deriveBifoldable, deriveBifunctor)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Effectful (Eff, (:>))
import Effectful.Reader.Static (asks, local, runReader)
import Frontend.Syntax qualified as S
import Name (Fresh, Id, Symbol, fresh)
import Pretty qualified as P
import Prettyprinter (Pretty (..), hsep, parens, tupled)
import Type (Type (..), TypeF (Fun))

data FunDef b r = FunDef {name :: b, params :: [Binder b Type], ret :: Type, rhs :: r}
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

funType :: FunDef b r -> Type
funType FunDef {params, ret = Type cod} = Type (Fun [dom | Binder {ty = Type dom} <- params] cod)

data GenExp b v
  = Lit Lit
  | Var v
  | PrimOp (PrimOp v)
  | App v [v]
  | Jump v [v]
  | If v (GenExp b v) (GenExp b v)
  | Let (Binder b Type) (GenExp b v) (GenExp b v)
  | LetRec (FunDef b (GenExp b v)) (GenExp b v)
  | LetJoin (FunDef b (GenExp b v)) (GenExp b v)
  | LetTuple [Binder b Type] v (GenExp b v)
  deriving stock (Show, Eq, Ord, Functor, Foldable)

type Exp = GenExp Id Id

instance Pretty Exp where
  pretty = \case
    Lit lit -> pretty lit
    Var ident -> pretty ident
    PrimOp op -> pretty op
    App fun args -> hsep (pretty fun : (pretty <$> args))
    Jump j args -> hsep ("jump" : P.target j : (pretty <$> args))
    If cnd thn els -> P.ifThenElse (pretty cnd) (pretty thn) (pretty els)
    Let binder rhs body -> P.letIn (pretty binder) (pretty rhs) (pretty body)
    LetRec FunDef {name, params, ret, rhs} body ->
      P.letFun "let rec" (pretty name) (parens . pretty <$> params) (pretty ret) (pretty rhs) (pretty body)
    LetJoin FunDef {name, params, ret, rhs} body ->
      P.letFun "let join" (P.target name) (parens . pretty <$> params) (pretty ret) (pretty rhs) (pretty body)
    LetTuple binders rhs body -> P.letIn (tupled (pretty <$> binders)) (pretty rhs) (pretty body)

traverseTails :: (Applicative f) => (Exp -> f Exp) -> Exp -> f Exp
traverseTails f = go
  where
    go = \case
      leaf@(Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> f leaf
      If cnd thn els -> If cnd <$> go thn <*> go els
      Let binder rhs body -> Let binder rhs <$> go body
      LetRec fundef body -> LetRec fundef <$> go body
      LetJoin fundef body -> LetJoin <$> traverse go fundef <*> go body
      LetTuple binders rhs body -> LetTuple binders rhs <$> go body

mapTails :: (Exp -> Exp) -> Exp -> Exp
mapTails f = runIdentity . traverseTails (Identity . f)

foldTails :: (Monoid m) => (Exp -> m) -> Exp -> m
foldTails f = getConst . traverseTails (Const . f)

universe :: Exp -> [Exp]
universe e =
  e : case e of
    (Lit {}; Var {}; PrimOp {}; App {}; Jump {}) -> []
    If _ thn els -> universe thn <> universe els
    Let _ rhs body -> universe rhs <> universe body
    LetRec FunDef {rhs} body -> universe rhs <> universe body
    LetJoin FunDef {rhs} body -> universe rhs <> universe body
    LetTuple _ _ body -> universe body

freeVars :: Exp -> S.Set Id
freeVars = \case
  Lit {} -> S.empty
  Var ident -> S.singleton ident
  PrimOp op -> foldMap S.singleton op
  If cnd thn els -> S.singleton cnd <> freeVars thn <> freeVars els
  App fun args -> S.fromList $ fun : args
  Jump join args -> S.fromList $ join : args
  Let binder rhs body -> freeVars rhs <> (S.delete binder.name (freeVars body))
  LetRec FunDef {name, params, rhs} body -> S.difference (freeVars rhs) (S.fromList (name : ((.name) <$> params))) <> S.delete name (freeVars body)
  LetJoin FunDef {name, params, rhs} body -> S.difference (freeVars rhs) (S.fromList (name : ((.name) <$> params))) <> S.delete name (freeVars body)
  LetTuple binders rhs body -> S.singleton rhs <> (freeVars body S.\\ S.fromList ((.name) <$> binders))

insertLet :: (Fresh :> es) => Type -> Eff es Exp -> (Id -> Eff es Exp) -> Eff es Exp
insertLet ty rhsM k = do
  rhs <- rhsM
  case rhs of
    Var x -> k x
    _ -> do
      name <- fresh "T"
      body <- k name
      pure $ Let Binder {name, ty} rhs body

kNormal :: (Fresh :> es) => S.Typed -> Eff es Exp
kNormal = runReader (M.empty :: M.Map Symbol Id) . go
  where
    go (_ :< t) = evalContT $ case t of
      S.Lit lit -> pure $ Lit lit
      S.Var sym -> Var <$> lift (asks (M.findWithDefault (error "kNormal(unreachable)") sym))
      S.PrimOp op -> PrimOp <$> traverse atomize op
      S.If cnd thn els -> If <$> atomize cnd <*> lift (go thn) <*> lift (go els)
      S.Let binder rhs body -> do
        rhs' <- lift (go rhs)
        binder' <- bind binder
        body' <- lift (go body)
        pure $ Let binder' rhs' body'
      S.LetRec S.FunBind {name, params, ret, rhs} body -> do
        name' <- bindName name
        (params', rhs') <- lift . evalContT $ do
          params' <- traverse bind params
          (params',) <$> lift (go rhs)
        LetRec FunDef {name = name', params = params', ret, rhs = rhs'} <$> lift (go body)
      S.App fun args -> App <$> atomize fun <*> traverse atomize args
      S.LetTuple binders rhs body -> do
        rhs' <- atomize rhs
        binders' <- traverse bind binders
        LetTuple binders' rhs' <$> lift (go body)
      where
        atom ty = ContT . insertLet ty
        atomize e = atom (snd (extract e)) (go e)
        bindName sym = ContT \k -> do
          ident <- fresh sym
          local (M.insert sym ident) (k ident)
        bind b = Binder <$> bindName b.name <*> pure b.ty

deriveBifunctor ''FunDef
deriveBifoldable ''FunDef
deriveBifunctor ''GenExp
deriveBifoldable ''GenExp
