module Part2.Tasks where

import Util (notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
l |+| r = BinaryTerm Plus l r

infixl 6 |+|

(|-|) :: Term -> Term -> Term
l |-| r = BinaryTerm Minus l r

infixl 6 |-|

(|*|) :: Term -> Term -> Term
l |*| r = BinaryTerm Times l r

infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement (Variable varName') = if varName' == varName then replacement else (Variable varName')
replaceVar varName replacement (BinaryTerm op l r) = BinaryTerm op (replaceVar varName replacement l) (replaceVar varName replacement r)
replaceVar varName replacement expression = expression

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (IntConstant c) = IntConstant (c)
evaluate (BinaryTerm op l r) =
  let l' = evaluate l
      r' = evaluate r
   in case (l', r') of
        (IntConstant l'', IntConstant r'') ->
          case op of
            Plus -> IntConstant (l'' + r'')
            Minus -> IntConstant (l'' - r'')
            Times -> IntConstant (l'' * r'')
        _ -> BinaryTerm op l' r'
evaluate expression = expression
