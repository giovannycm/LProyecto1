module MiniLisp where

import Lex (lexer)
import Grammars (parse)
import Desugar (desugar)
import Interp (eval, Result(..))

import System.IO (hFlush, stdout)

-- Función principal para ejecutar una expresión completa
runLisp :: String -> Result
runLisp input = 
  case parse (lexer input) of
    expr -> 
      let coreExpr = desugar expr
      in eval coreExpr
    -- Note: Un parser real deberia tener manejo de errores para el parser.

-- Bucle de lectura-evaluación-impresión (REPL)
repl :: IO ()
repl = do
  putStr "minilisp> "
  hFlush stdout
  input <- getLine
  if input == ":quit"
    then putStrLn "Saliendo de MiniLisp."
    else do
      case runLisp input of
        RVal val -> print val
        RErr err -> putStrLn $ "RUNTIME ERROR: " ++ err
      repl

-- Función main del programa
main :: IO ()
main = do
  putStrLn "--- MiniLisp Interpreter v1.0 (UNAM) ---"
  putStrLn "Escribe ':quit' para salir."
  repl