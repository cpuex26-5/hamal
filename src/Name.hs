module Name (Symbol (..), Id, Label (..), Fresh, fresh, refresh, runFresh, refreshAnn) where

import Buildable (Buildable (..))
import Data.ByteString.Builder (intDec, shortByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Short (ShortByteString)
import Data.ByteString.Short qualified as SBS
import Data.String (IsString)
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Static (SideEffects (..), StaticRep, evalStaticRep, stateStaticRep)
import Prettyprinter (Pretty (..))

newtype Symbol = Symbol ShortByteString
  deriving newtype (Show, Eq, Ord, Semigroup, IsString)

data Id = Id {unique :: Int, hint :: Symbol}
  deriving stock (Eq, Ord)

data Label = Local Id | Global Symbol
  deriving stock (Show, Eq)

instance Pretty Symbol where
  pretty (Symbol sym) = pretty (BS8.unpack (SBS.fromShort sym))

instance Buildable Symbol where
  build (Symbol sym) = shortByteString sym

instance Show Id where
  show Id {unique, hint} = show hint <> "." <> show unique

instance Pretty Id where
  pretty Id {unique, hint} = pretty hint <> "." <> pretty unique

instance Pretty Label where
  pretty = \case
    Local ident -> "@" <> pretty ident
    Global sym -> "@" <> pretty sym

instance Buildable Label where
  build = \case
    Local Id {unique, hint} -> build hint <> "_" <> intDec unique
    Global sym -> build sym

data Fresh :: Effect

type instance DispatchOf Fresh = Static NoSideEffects

newtype instance StaticRep Fresh = Counter Int

runFresh :: Eff (Fresh : es) a -> Eff es a
runFresh = evalStaticRep (Counter 1)

fresh :: (Fresh :> es) => Symbol -> Eff es Id
fresh hint = refresh Id {hint, unique = 0}

refresh :: (Fresh :> es) => Id -> Eff es Id
refresh name = stateStaticRep \(Counter n) -> (name {unique = n}, Counter (n + 1))

refreshAnn :: (Fresh :> es) => Symbol -> Id -> Eff es Id
refreshAnn ann name = refresh (name {hint = name.hint <> "_" <> ann})
