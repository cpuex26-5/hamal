module Frontend.Token (Token (..), symbol, literal, identOf, intOf, floatOf, boolOf) where

import Control.Monad (guard)
import Data.ByteString (toStrict)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.ByteString.Short (toShort)
import Data.Int (Int32)
import Frontend.SrcSpan (Located (..), SrcSpan)
import Name (Symbol (..))
import Prelude hiding (span)

data Token
  = TIdent BS.ByteString
  | TInt Int32
  | TFloat Float
  | TBool Bool
  | TLet
  | TRec
  | TIn
  | TIf
  | TThen
  | TElse
  | TPlus
  | TMinus
  | TTimes
  | TDivide
  | TPlusDot
  | TMinusDot
  | TTimesDot
  | TDivideDot
  | TEq
  | TNeq
  | TLt
  | TLe
  | TGt
  | TGe
  | TEqDot
  | TNeqDot
  | TLtDot
  | TLeDot
  | TGtDot
  | TGeDot
  | TLPar
  | TRPar
  | TComma
  | TSemicolon
  | TDot
  | TLeftArrow
  | TEof
  deriving stock (Eq, Show)

symbol :: Token -> Located Token -> Maybe SrcSpan
symbol token Located {value, span} = span <$ guard (value == token)

literal :: (Token -> Maybe a) -> Located Token -> Maybe (Located a)
literal = traverse

identOf :: Token -> Maybe Symbol
identOf (TIdent ident) = Just . Symbol . toShort . toStrict $ ident
identOf _ = Nothing

intOf :: Token -> Maybe Int32
intOf (TInt int) = Just int
intOf _ = Nothing

floatOf :: Token -> Maybe Float
floatOf (TFloat float) = Just float
floatOf _ = Nothing

boolOf :: Token -> Maybe Bool
boolOf (TBool bool) = Just bool
boolOf _ = Nothing
