{-# LANGUAGE TemplateHaskell #-}

module Basic (Lit (..), PrimOp (..), Rel (..), Cmp (..), Binder (..), compareOf, negateRel) where

import Data.Bifunctor.TH (deriveBifoldable, deriveBifunctor, deriveBitraversable)
import Data.Functor.Classes (Show1)
import Data.Int (Int32)
import GHC.Generics (Generic1)
import Generic.Data (Generically1 (..))
import Imm (UImm)
import Prettyprinter (Pretty (..), tupled, (<+>))

data Lit
  = Unit
  | Bool Bool
  | Int Int32
  | Float Float
  deriving stock (Show, Eq, Ord)

data PrimOp a
  = Not a
  | Xor a a
  | Neg a
  | Add a a
  | Sub a a
  | Slli a (UImm 5)
  | Srai a (UImm 5)
  | FNeg a
  | FAdd a a
  | FSub a a
  | FMul a a
  | FDiv a a
  | FSqrt a
  | FAbs a
  | Floor a
  | Set Cmp a a
  | Tuple [a]
  | Array a a
  | Get a a
  | Put a a a
  | FloatOfInt a
  | IntOfFloat a
  | In a
  | Out a
  | Coerce a
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable, Generic1)
  deriving (Show1) via Generically1 PrimOp

data Rel = Eq | Neq | Lt | Le | Gt | Ge
  deriving stock (Show, Eq, Ord)

compareOf :: (Ord a) => Rel -> a -> a -> Bool
compareOf rel lhs rhs = case rel of
  Eq -> lhs == rhs
  Neq -> lhs /= rhs
  Lt -> lhs < rhs
  Le -> lhs <= rhs
  Gt -> lhs > rhs
  Ge -> lhs >= rhs

negateRel :: Rel -> Rel
negateRel = \case
  Eq -> Neq
  Neq -> Eq
  Lt -> Ge
  Le -> Gt
  Gt -> Le
  Ge -> Lt

data Cmp = ICmp Rel | FCmp Rel
  deriving stock (Show, Eq, Ord)

data Binder n t = Binder {name :: n, ty :: t}
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

instance Pretty Lit where
  pretty = \case
    Unit -> "()"
    Bool bool -> pretty bool
    Int int -> pretty int
    Float float -> pretty float

instance (Pretty a) => Pretty (PrimOp a) where
  pretty = \case
    Not e -> "not" <+> pretty e
    Xor l r -> "xor" <+> pretty l <+> pretty r
    Neg e -> "-" <+> pretty e
    Add l r -> pretty l <+> "+" <+> pretty r
    Sub l r -> pretty l <+> "-" <+> pretty r
    Slli e shamt -> pretty e <+> "<<" <+> pretty shamt
    Srai e shamt -> pretty e <+> "/" <+> pretty shamt
    FNeg e -> "-." <+> pretty e
    FAdd l r -> pretty l <+> "+." <+> pretty r
    FSub l r -> pretty l <+> "-." <+> pretty r
    FMul l r -> pretty l <+> "*." <+> pretty r
    FDiv l r -> pretty l <+> "/." <+> pretty r
    FSqrt e -> "sqrt" <+> pretty e
    FAbs e -> "fabs" <+> pretty e
    Floor e -> "floor" <+> pretty e
    Set cmp l r -> "set" <+> pretty l <+> pretty cmp <+> pretty r
    Tuple es -> tupled (pretty <$> es)
    Array n x -> "Array.make" <+> pretty n <+> pretty x
    Get arr idx -> pretty arr <> ".(" <> pretty idx <> ")"
    Put arr idx rhs -> pretty arr <> ".(" <> pretty idx <> ")" <+> "<-" <+> pretty rhs
    FloatOfInt e -> "float_of_int" <+> pretty e
    IntOfFloat e -> "int_of_float" <+> pretty e
    In e -> "read_byte" <+> pretty e
    Out e -> "print_byte" <+> pretty e
    Coerce e -> "coerce" <+> pretty e

instance Pretty Rel where
  pretty Eq = "="
  pretty Neq = "<>"
  pretty Lt = "<"
  pretty Le = "<="
  pretty Gt = ">"
  pretty Ge = ">="

instance Pretty Cmp where
  pretty = \case
    ICmp rel -> pretty rel
    FCmp rel -> pretty rel <> "."

instance (Pretty n, Pretty t) => Pretty (Binder n t) where
  pretty Binder {name, ty} = pretty name <+> ":" <+> pretty ty

deriveBifunctor ''Binder
deriveBifoldable ''Binder
deriveBitraversable ''Binder
