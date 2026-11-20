module Lint (Violation (..), Lint) where

import Prettyprinter (Pretty (..), align, (<+>))

data Violation where
  Violation :: (Show a, Pretty a) => String -> a -> Violation

type Lint a = a -> [Violation]

instance Pretty Violation where
  pretty (Violation rule culprit) = pretty rule <> ":" <+> align (pretty culprit)

deriving stock instance Show Violation
