{
module Frontend.Parser (parse) where

import Basic
import Control.Comonad
import Control.Comonad.Cofree
import Data.Bits
import Data.Foldable1
import Data.Int
import Data.Maybe
import Data.List.NonEmpty
import Frontend.Lexer
import Frontend.SrcSpan
import Frontend.Syntax
import Frontend.Token
import Imm
import Name
}

%name parse
%tokentype { Located Token }
%error { parseError }
%monad { Alex } { >>= } { pure }
%lexer { lexer } { Located { value = TEof } }
%expect 0

%token
  ident       { (literal identOf -> Just $$) }
  bool        { (literal boolOf -> Just $$) }
  int         { (literal intOf -> Just $$) }
  float       { (literal floatOf -> Just $$) }
  let         { (symbol TLet -> Just $$) }
  rec         { (symbol TRec -> Just $$) }
  in          { (symbol TIn -> Just $$) }
  if          { (symbol TIf -> Just $$) }
  then        { (symbol TThen -> Just $$) }
  else        { (symbol TElse -> Just $$) }
  '+'         { (symbol TPlus -> Just $$) }
  '-'         { (symbol TMinus -> Just $$) }
  '*'         { (symbol TTimes -> Just $$) }
  '/'         { (symbol TDivide -> Just $$) }
  '+.'        { (symbol TPlusDot -> Just $$) }
  '-.'        { (symbol TMinusDot -> Just $$) }
  '*.'        { (symbol TTimesDot -> Just $$) }
  '/.'        { (symbol TDivideDot -> Just $$) }
  '='         { (symbol TEq -> Just $$) }
  '<>'        { (symbol TNeq -> Just $$) }
  '<'         { (symbol TLt -> Just $$) }
  '<='        { (symbol TLe -> Just $$) }
  '>'         { (symbol TGt -> Just $$) }
  '>='        { (symbol TGe -> Just $$) }
  '=.'        { (symbol TEqDot -> Just $$) }
  '<>.'       { (symbol TNeqDot -> Just $$) }
  '<.'        { (symbol TLtDot -> Just $$) }
  '<=.'       { (symbol TLeDot -> Just $$) }
  '>.'        { (symbol TGtDot -> Just $$) }
  '>=.'       { (symbol TGeDot -> Just $$) }
  '('         { (symbol TLPar -> Just $$) }
  ')'         { (symbol TRPar -> Just $$) }
  ','         { (symbol TComma -> Just $$) }
  ';'         { (symbol TSemicolon -> Just $$) }
  '.'         { (symbol TDot -> Just $$) }
  '<-'        { (symbol TLeftArrow -> Just $$) }

%nonassoc in
%right prec_let
%right ';'
%right prec_if
%right '<-'
%nonassoc prec_tuple
%left ','
%left '=' '<>' '<' '>' '<=' '>=' '=.' '<>.' '<.' '>.' '<=.' '>=.'
%left '+' '-' '+.' '-.'
%left '*' '/' '*.' '/.'
%right prec_unary_minus
%left prec_app
%left '.'

%%

expr :: { Parsed }
  : simple_expr { $1 }
  | '-' expr %prec prec_unary_minus { case $2 of
                                        ann :< Lit (Float float) -> $1 <> ann :< Lit (Float (-float))
                                        ann :< _                 -> $1 <> ann :< PrimOp (Neg $2) }
  | '-.' expr %prec prec_unary_minus { $1 <> extract $2 :< PrimOp (FNeg $2) }

  | expr '+'  expr { extract $1 <> extract $3 :< PrimOp (Add $1 $3) }
  | expr '-'  expr { extract $1 <> extract $3 :< PrimOp (Sub $1 $3) }
  | expr '*'  int  { extract $1 <> $3.span    :< PrimOp (pseudoMul $1 $3.value) }
  | expr '/'  int  { extract $1 <> $3.span    :< PrimOp (pseudoDiv $1 $3.value) }

  | expr '+.' expr { extract $1 <> extract $3 :< PrimOp (FAdd $1 $3) }
  | expr '-.' expr { extract $1 <> extract $3 :< PrimOp (FSub $1 $3) }
  | expr '*.' expr { extract $1 <> extract $3 :< PrimOp (FMul $1 $3) }
  | expr '/.' expr { extract $1 <> extract $3 :< PrimOp (FDiv $1 $3) }

  | expr '='  expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Eq ) $1 $3) }
  | expr '<>' expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Neq) $1 $3) }
  | expr '<'  expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Lt ) $1 $3) }
  | expr '<=' expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Le ) $1 $3) }
  | expr '>'  expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Gt ) $1 $3) }
  | expr '>=' expr { extract $1 <> extract $3 :< PrimOp (Set (ICmp Ge ) $1 $3) }

  | expr '=.'  expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Eq ) $1 $3) }
  | expr '<>.' expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Neq) $1 $3) }
  | expr '<.'  expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Lt ) $1 $3) }
  | expr '<=.' expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Le ) $1 $3) }
  | expr '>.'  expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Gt ) $1 $3) }
  | expr '>=.' expr { extract $1 <> extract $3 :< PrimOp (Set (FCmp Ge ) $1 $3) }

  | if expr then expr else expr %prec prec_if { $1 <> extract $6 :< If $2 $4 $6 }
  | let ident '=' expr in expr %prec prec_let { $1 <> extract $6 :< Let (binder $2.value) $4 $6 }
  | let rec funbind in expr    %prec prec_let { $1 <> extract $5 :< LetRec $3 $5 }
  | simple_expr parameters     %prec prec_app { foldMap1 extract ($1 :| $2) :< App $1 $2 }
  | elems %prec prec_tuple { foldMap1 extract $1 :< PrimOp (Tuple (toList $1)) }
  | let '(' pattern ')' '=' expr in expr { $1 <> extract $8 :< LetTuple (binder <\$> $3) $6 $8 }
  | simple_expr '.' '(' expr ')' '<-' expr { extract $1 <> extract $7 :< PrimOp (Put $1 $4 $7) }
  | expr ';' expr { extract $1 <> extract $3 :< Let (binder "_") $1 $3 }

simple_expr :: { Parsed }
  : '(' expr ')'                  { $2 }
  | '(' ')'                       { $1 <> $2 :< Lit Unit }
  | bool                          { $1.span :< Lit (Bool $1.value) }
  | int                           { $1.span :< Lit (Int $1.value) }
  | float                         { $1.span :< Lit (Float $1.value) }
  | ident                         { $1.span :< Var $1.value }
  | simple_expr '.' '(' expr ')'  { extract $1 <> $5 :< PrimOp (Get $1 $4) }

funbind :: { FunBind () Parsed }
  : ident arguments '=' expr { FunBind { name = $1.value, params = binder <\$> $2, ret = (), rhs = $4 } }

arguments :: { [Symbol] }
  : ident arguments { $1.value : $2 }
  | ident           { [$1.value] }

parameters :: { [Parsed] }
  : parameters simple_expr %prec prec_app { $1 <> [$2] }
  | simple_expr            %prec prec_app { [$1] }

elems :: { NonEmpty (Parsed) }
  : elems ',' expr { $1 <> pure $3 }
  | expr  ',' expr { $1 :| pure $3 }

pattern :: { [Symbol] }
  : pattern ',' ident { $1 <> [$3.value] }
  | ident   ',' ident { [$1.value, $3.value] }

{
binder :: Symbol -> Binder Symbol ()
binder name = Binder { name, ty = () }

pseudoMul, pseudoDiv :: Parsed -> Int32 -> PrimOp Parsed
pseudoMul e n
  | n > 0 && n .&. (n - 1) == 0 = Slli e (fromMaybe (error "Parse error: too big shamt") (uimm (countTrailingZeros n)))
  | otherwise = error "Parse error: the right hand side of '*' must be a literal which is some power of two."
pseudoDiv e n
  | n > 0 && n .&. (n - 1) == 0 = Srai e (fromMaybe (error "Parse error: too big shamt") (uimm (countTrailingZeros n)))
  | otherwise = error "Parse error: the right hand side of '/' must be a literal which is some power of two."

parseError :: Located Token -> Alex a
parseError _ = do
  (AlexPn _ line column, _, _, _) <- alexGetInput
  alexError $ "Parse error at line " <> show line <> ", column " <> show column

lexer :: (Located Token -> Alex a) -> Alex a
lexer = (=<< alexMonadScan)
}
