{-# LANGUAGE TemplateHaskell #-}

module Frontend.Syntax (FunBind (..), ExpF (..), Parsed, Typed) where

import Basic (Binder, Cmp, Lit, PrimOp)
import Control.Comonad.Cofree (Cofree (..))
import Data.Bifunctor.TH (deriveBifoldable, deriveBifunctor, deriveBitraversable)
import Data.Functor.Classes (Show1)
import Frontend.SrcSpan (SrcSpan)
import GHC.Generics (Generic1)
import Generic.Data (Generically1 (..))
import Name (Symbol)
import Pretty qualified as P
import Prettyprinter (Pretty (..), hsep, parens, tupled, (<+>))
import Type (Type)

data FunBind t r = FunBind {name :: Symbol, params :: [Binder Symbol t], ret :: t, rhs :: r}
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable, Generic1)
  deriving (Show1) via Generically1 (FunBind t)

data ExpF t r
  = Lit Lit
  | Var Symbol
  | PrimOp (PrimOp r)
  | Cmp Cmp r r
  | If r r r
  | Let (Binder Symbol t) r r
  | LetRec (FunBind t r) r
  | LetTuple [Binder Symbol t] r r
  | App r [r]
  deriving stock (Show, Eq, Functor, Foldable, Traversable, Generic1)
  deriving (Show1) via Generically1 (ExpF t)

type Parsed = Cofree (ExpF ()) SrcSpan

type Typed = Cofree (ExpF Type) (SrcSpan, Type)

newtype Operand t a = Operand (Cofree (ExpF t) a)

instance (Pretty t) => Pretty (Operand t a) where
  pretty (Operand e@(_ :< expr)) = case expr of
    (Lit {}; Var {}) -> pretty e
    _ -> parens (pretty e)

instance (Pretty t) => Pretty (Cofree (ExpF t) a) where
  pretty (_ :< expr) = case expr of
    Lit lit -> pretty lit
    Var sym -> pretty sym
    PrimOp op -> pretty (Operand <$> op)
    Cmp cmp lhs rhs -> pretty (Operand lhs) <+> pretty cmp <+> pretty (Operand rhs)
    If cnd thn els -> P.ifThenElse (pretty cnd) (pretty thn) (pretty els)
    Let binder rhs body -> P.letIn (pretty binder) (pretty rhs) (pretty body)
    LetRec FunBind {name, params, ret, rhs} body ->
      P.letFun "let rec" (pretty name) (parens . pretty <$> params) (pretty ret) (pretty rhs) (pretty body)
    LetTuple binders rhs body -> P.letIn (tupled (pretty <$> binders)) (pretty rhs) (pretty body)
    App fun args -> hsep (pretty . Operand <$> fun : args)

deriveBifunctor ''FunBind
deriveBifoldable ''FunBind
deriveBitraversable ''FunBind
deriveBifunctor ''ExpF
deriveBifoldable ''ExpF
deriveBitraversable ''ExpF
