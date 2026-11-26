module Part2.Tasks where

import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 6 |+|
infixl 6 |-|
infixl 7 |*|

(|+|) :: Term -> Term -> Term
(|+|) l r = BinaryTerm Plus l r
(|-|) :: Term -> Term -> Term
(|-|) l r = BinaryTerm Minus l r
(|*|) :: Term -> Term -> Term
(|*|) l r = BinaryTerm Times l r

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression@(Variable name)
  | name == varName = replacement
  | otherwise       = expression
replaceVar varName replacement (BinaryTerm op lex rex) = BinaryTerm op lex' rex'
  where
    lex' = replaceVar varName replacement lex
    rex' = replaceVar varName replacement rex
replaceVar _ _ expression = expression


applyOperation :: BinaryOp -> Int -> Int -> Int
applyOperation Plus a b = a + b
applyOperation Minus a b = a - b
applyOperation Times a b = a * b

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm op lex rex) =
  case lex' of
    IntConstant lv ->
      case rex' of
        IntConstant rv -> IntConstant (applyOperation op lv rv)
        _ -> BinaryTerm op lex' rex'
    _ -> BinaryTerm op lex' rex'
  where
    lex' = evaluate lex
    rex' = evaluate rex
evaluate expression = expression
