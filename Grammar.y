{
module Grammars (ASA(..), parse) where

import Lex (Token(..),lexer)
}

%name parse
%tokentype { Token }
%error { parseError }

%token
    var     { TokenId $$ }
    int     { TokenNum $$ }
    bool    { TokenBool $$ }
    '+'     { TokenSuma }
    '*'     { TokenMult }
    '/'     { TokenDiv }
    '-'     { TokenResta }
    "not"   { TokenNot }
    "if0"   { TokenIf0 }
    "if"    { TokenIf }
    '('     { TokenPA }
    ')'     { TokenPC }
    "let"   { TokenLet }
    "letrec" { TokenLetRec }
    "lambda" { TokenLambda }
    "add1" { TokenAdd1 }
    "sub1" { TokenSub1 }
    "sqrt" { TokenSqrt }
    "expt" { TokenExpt }
    '='     { TokenEq }
    '<'     { TokenLt }
    '>'     { TokenGt }
    '<='    { TokenLte }
    '>='    { TokenGte }
    '!='    { TokenNeq }

%%

ASA : expr  { $1 }

expr : var                      { Id $1 }
     | int                      { Num $1 }
     | bool                     { Boolean $1 }
     | '(' '+' expr expr ')'    { Add $3 $4 }
     | '(' '*' expr expr ')'    { Mult $3 $4 }
     | '(' '/' expr expr ')'    { Div $3 $4 }
     | '(' '-' expr expr ')'    { Sub $3 $4 }
     | '(' "not" expr ')'       { Not $3 }
     | '(' "if0" expr expr expr ')' { If0 $3 $4 $5 }
     | '(' "if" expr expr expr ')' { If $3 $4 $5 }
     | '(' "add1" expr ')'      { Add1 $3 }
     | '(' "sub1" expr ')'      { Sub1 $3 }
     | '(' "sqrt" expr ')'      { Sqrt $3 }
     | '(' "expt" expr expr ')' { Expt $3 $4 }
     | '(' '=' expr expr ')'    { Eq $3 $4 }
     | '(' '<' expr expr ')'    { Lt $3 $4 }
     | '(' '>' expr expr ')'    { Gt $3 $4 }
     | '(' '<=' expr expr ')'   { Lte $3 $4 }
     | '(' '>=' expr expr ')'   { Gte $3 $4 }
     | '(' '!=' expr expr ')'   { Neq $3 $4 }
     | '(' "let" '(' var expr ')' expr ')' { Let $4 $5 $7 }
     | '(' "letrec" '(' var expr ')' expr ')' { LetRec $4 $5 $7 }
     | '(' "lambda" '(' var ')' expr ')' { Lambda $4 $6 }
     | '(' expr expr ')'        { App $2 $3 }

{
parseError :: [Token] -> a
parseError _ = error "Parse error"

data ASA
  = Id String
  | Num Int
  | Boolean Bool
  | Add ASA ASA
  | Mult ASA ASA
  | Div ASA ASA
  | Sub ASA ASA
  | Not ASA
  | If0 ASA ASA ASA
  | If ASA ASA ASA
  | Add1 ASA
  | Sub1 ASA
  | Sqrt ASA
  | Expt ASA ASA
  | Eq ASA ASA
  | Lt ASA ASA
  | Gt ASA ASA
  | Lte ASA ASA
  | Gte ASA ASA
  | Neq ASA ASA
  | Let String ASA ASA
  | LetRec String ASA ASA
  | Lambda String ASA
  | App ASA ASA
  deriving (Show, Eq)
}