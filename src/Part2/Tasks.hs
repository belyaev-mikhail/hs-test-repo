module Part2.Tasks where

import           Data.Maybe       (fromMaybe)
import           GHC.ResponseFile (expandResponse)
import           Lambdas          (replace)
import           Util             (notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
infixl 6 |+|
(|+|) = BinaryTerm Plus
(|-|) :: Term -> Term -> Term
infixl 6 |-|
(|-|) = BinaryTerm Minus
(|*|) :: Term -> Term -> Term
infixr 7 |*|
(|*|) = BinaryTerm Times

applyOp :: BinaryOp -> Int -> Int -> Int
applyOp Plus  = (+)
applyOp Minus = (-)
applyOp Times = (*)

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement var@Variable {varName=varName1}
    | varName == varName1 = replacement
    | otherwise = var
replaceVar _ _ con@(IntConstant _) = con
replaceVar varName replacement con@(BinaryTerm op a b) = BinaryTerm {
    op = op,
    lhv = recc a,
    rhv = recc b
}
    where
        recc = replaceVar varName replacement

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate x = maybe x IntConstant $ tryEvaluate x

tryEvaluate :: Term -> Maybe Int
tryEvaluate (IntConstant x) = Just x
tryEvaluate (BinaryTerm op a b) = do
   aN <- tryEvaluate a
   bN <- tryEvaluate b
   return $ applyOp op aN bN
tryEvaluate _ = Nothing
