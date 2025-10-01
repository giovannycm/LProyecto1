module Desugar (desugar, CoreASA(..)) where

import Grammars (ASA(..))

-- Definición del ASA del Núcleo (CoreASA)
-- En el Core, simplificamos los operadores a binarios y eliminamos el azúcar.
data CoreASA
  = CId String
  | CNum Int
  | CBoolean Bool
  | CAdd CoreASA CoreASA
  | CSub CoreASA CoreASA
  | CMult CoreASA CoreASA
  | CDiv CoreASA CoreASA
  | CNot CoreASA
  | CIf CoreASA CoreASA CoreASA
  | CLet String CoreASA CoreASA  -- Solo let (letrec se desazucara)
  | CLam String CoreASA          -- Currificada, solo 1 argumento
  | CApp CoreASA CoreASA
  | CEq CoreASA CoreASA
  | CLt CoreASA CoreASA
  | CGt CoreASA CoreASA
  -- Agregar más constructores para Listas/Pares del núcleo (Nil, Cons, CPair, etc.)
  deriving (Show, Eq)

-- Función de desazucaramiento (desugaring)
-- Traduce una expresión de Superficie (ASA) a una expresión de Núcleo (CoreASA)
desugar :: ASA -> CoreASA
desugar (Id s) = CId s
desugar (Num n) = CNum n
desugar (Boolean b) = CBoolean b

-- Reglas de Desazucaramiento

-- Azúcar Aritmética
-- Regla: ADD1(e) -> ADD(e, 1)
desugar (Add1 e) = CAdd (desugar e) (CNum 1)
-- Regla: SUB1(e) -> SUB(e, 1)
desugar (Sub1 e) = CSub (desugar e) (CNum 1)
-- Regla: IF0(e1, e2, e3) -> IF(EQ(e1, 0), e2, e3)
desugar (If0 e1 e2 e3) = CIf (CEq (desugar e1) (CNum 0)) (desugar e2) (desugar e3)

-- Operadores Binarios (Passthrough)
desugar (Add e1 e2) = CAdd (desugar e1) (desugar e2)
desugar (Sub e1 e2) = CSub (desugar e1) (desugar e2)
desugar (Mult e1 e2) = CMult (desugar e1) (desugar e2)
desugar (Div e1 e2) = CDiv (desugar e1) (desugar e2)
desugar (Not e) = CNot (desugar e)
desugar (If e1 e2 e3) = CIf (desugar e1) (desugar e2) (desugar e3)
desugar (App e1 e2) = CApp (desugar e1) (desugar e2)
desugar (Eq e1 e2) = CEq (desugar e1) (desugar e2)

-- Aquí deben ir las implementaciones formales para:
-- 1. Currificación: para lambda con más de un argumento.
-- 2. Let*: para desazucararlo a let anidados.
-- 3. LetRec: para desazucararlo usando la combinador Y.
-- 4. Operadores variádicos: para desazucararlos a binarios.
-- 5. Listas y Pares: desazucarar corchetes y head/tail a Cons/Nil.

-- Placeholder para los constructores que requieren más lógica
desugar (Let i v b) = CLet i (desugar v) (desugar b)
desugar (LetRec i v b) = error "LetRec desugaring not yet implemented: requires Y-combinator"
desugar (Lambda i b) = CLam i (desugar b)
desugar (Expt e1 e2) = error "Expt desugaring not yet implemented: requires recursive definition"
desugar (Sqrt e) = error "Sqrt desugaring not yet implemented: requires external function"
desugar (Lt e1 e2) = error "Comparison desugaring not yet implemented"
desugar (Gt e1 e2) = error "Comparison desugaring not yet implemented"
desugar (Lte e1 e2) = error "Comparison desugaring not yet implemented"
desugar (Gte e1 e2) = error "Comparison desugaring not yet implemented"
desugar (Neq e1 e2) = error "Comparison desugaring not yet implemented"