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
(|+|) left right = BinaryTerm Plus left right
(|-|) :: Term -> Term -> Term
(|-|) left right = BinaryTerm Minus left right
(|*|) :: Term -> Term -> Term
(|*|) left right = BinaryTerm Times left right 

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = 
   case expression of 
      IntConstant constant -> 
         IntConstant constant 
      Variable name ->
         if name == varName 
            then replacement
            else Variable name
      BinaryTerm op left right -> 
         BinaryTerm op (replaceVar varName replacement left) (replaceVar varName replacement right)


-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate term =
    case term of
        IntConstant constant ->
            IntConstant constant
        Variable name ->
            Variable name
        BinaryTerm operation left right ->
            case (evaluate left, evaluate right) of
                (IntConstant leftValue, IntConstant rightValue) ->
                    IntConstant (apply operation leftValue rightValue)
                _ ->
                    term
apply :: BinaryOp -> Int -> Int -> Int
apply Plus  left right = left + right
apply Minus left right = left - right
apply Times left right = left * right

isContainsOnlyConstants :: Term -> Bool
isContainsOnlyConstants term = 
   case term of 
      IntConstant constant ->
         True
      Variable var ->
         False 
      BinaryTerm op left right ->
         isContainsOnlyConstants left && isContainsOnlyConstants right
