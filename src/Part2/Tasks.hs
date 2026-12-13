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
(|+|) :: Term -> Term -> Term
(|+|) lhv rhv = BinaryTerm Plus lhv rhv

infixl 6 |-|
(|-|) :: Term -> Term -> Term
(|-|) lhv rhv = BinaryTerm Minus lhv rhv

infixl 7 |*|
(|*|) :: Term -> Term -> Term
(|*|) lhv rhv = BinaryTerm Times lhv rhv

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement (IntConstant value) =
   IntConstant value

replaceVar varName replacement (Variable name)
   | name == varName = replacement
   | otherwise = Variable name

replaceVar varName replacement (BinaryTerm op lhv rhv) =
   BinaryTerm op 
            (replaceVar varName replacement lhv)
            (replaceVar varName replacement rhv)

applyOp :: BinaryOp -> Int -> Int -> Int
applyOp op a b =
   case op of
      Plus  -> a + b
      Minus -> a - b
      Times -> a * b

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (IntConstant value) = IntConstant value

evaluate (Variable name) = Variable name

evaluate (BinaryTerm op lhv rhv) =
   case (evaluate lhv, evaluate rhv) of
      (IntConstant a, IntConstant b) -> IntConstant (applyOp op a b)
      (leftRes, rightRes)            -> BinaryTerm op leftRes rightRes
