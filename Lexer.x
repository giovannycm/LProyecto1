{
module Lex (Token(..), lexer) where
import Data.Char (isSpace)
}

%wrapper "basic"

$white = [\x20\x09\x0A\x0D\x0C\x0B]
$digit = 0-9
$letter = [A-Za-z_]
$idrest = [A-Za-z0-9_]

tokens :-

  $white+               ;

  \(                    { \_ -> TokenPA }
  \)                    { \_ -> TokenPC }
  \+                    { \_ -> TokenSuma }
  \* { \_ -> TokenMult }
  \/                    { \_ -> TokenDiv }
  \-                    { \_ -> TokenResta }
  "not"                 { \_ -> TokenNot }
  "if0"                 { \_ -> TokenIf0 }
  "if"                  { \_ -> TokenIf }
  "let"                 { \_ -> TokenLet }
  "letrec"              { \_ -> TokenLetRec }
  "lambda"              { \_ -> TokenLambda }
  "add1"                { \_ -> TokenAdd1 }
  "sub1"                { \_ -> TokenSub1 }
  "sqrt"                { \_ -> TokenSqrt }
  "expt"                { \_ -> TokenExpt }
  \=                    { \_ -> TokenEq }
  \<                    { \_ -> TokenLt }
  \>                    { \_ -> TokenGt }
  \<\=                  { \_ -> TokenLte }
  \>\=                  { \_ -> TokenGte }
  \!\=                  { \_ -> TokenNeq }

  "#t"                  { \_ -> TokenBool True }
  "#f"                  { \_ -> TokenBool False }

  $digit+               { \s -> TokenNum (read s) }

  $letter$idrest* { \s -> TokenId s }

  .                     { \s -> error ("Lexical error: caracter no reconocido = "
                                       ++ show s
                                       ++ " | codepoints = "
                                       ++ show (map fromEnum s)) }

{
data Token
  = TokenId String
  | TokenNum Int
  | TokenBool Bool
  | TokenSuma
  | TokenMult
  | TokenDiv
  | TokenResta
  | TokenNot
  | TokenIf0
  | TokenIf
  | TokenPA
  | TokenPC
  | TokenLet
  | TokenLetRec
  | TokenLambda
  | TokenAdd1
  | TokenSub1
  | TokenSqrt
  | TokenExpt
  | TokenEq
  | TokenLt
  | TokenGt
  | TokenLte
  | TokenGte
  | TokenNeq
  deriving (Show, Eq)

normalizeSpaces :: String -> String
normalizeSpaces = map (\c -> if isSpace c then '\x20' else c)

lexer :: String -> [Token]
lexer = alexScanTokens . normalizeSpaces
}