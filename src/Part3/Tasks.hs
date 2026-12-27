module Part3.Tasks where

import Util (notImplementedYet)
import qualified Data.Map as Map
-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc function n = function n : (finc function (n + 1))

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff function elemX = elemX : (ff function (function elemX))

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq listOfNumbers =
    let listOfDigits = concat (map numberToDigits listOfNumbers) -- получается список списков, чтобы все цифры были в одном большом списке есть concat
        digitMap = Map.fromList [(0,0),(1,0),(2,0),(3,0),(4,0),(5,0),(6,0),(7,0),(8,0),(9,0)]
        countedMap = countDigits listOfDigits digitMap -- мапа в которой уже посчитаны все частоты
    in mostFrequentDigit countedMap

-- число в список цифр
numberToDigits :: Int -> [Int]
numberToDigits number 
    | number < 0 = numberToDigits (abs number)
    | number >= 0 && number <= 9 = [number]
    | otherwise = [number `mod` 10] ++ (numberToDigits (number `div` 10)) 

--подсчет частоты встречающихся цифр
countDigits :: [Int] -> Map.Map Int Int -> Map.Map Int Int
countDigits [] digitMap = digitMap
countDigits (digit:rest) digitMap =
    countDigits rest (Map.insertWith (+) digit 1 digitMap) 

mostFrequentDigit :: Map.Map Int Int -> Int 
mostFrequentDigit digitMap = bestDigit 0 1
    where
        bestDigit current candidate 
            | candidate > 9 = current 
            | Map.lookup candidate digitMap > Map.lookup current digitMap = bestDigit candidate (candidate + 1)
            | otherwise = bestDigit current (candidate + 1)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq unsortedList = foldl uniqAdd [] unsortedList
--тут свертку использовал, 
--foldl :: (b -> a -> b) -> b -> [a] -> b
--берем аккамулятор b применяем функцию шага к элементу из [a] и кладем в новый аккумулятор b

--unique list -> element that we want to add -> result
uniqAdd :: (Eq a) => [a] -> a -> [a]
uniqAdd [] elem = [elem]
uniqAdd (head:tail) elem = 
    if head == elem 
        then (head:tail) 
        else head : (uniqAdd tail elem)


-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f lst = foldl (addToGroup f) [] lst

-- добавить один элемент x в список групп
addToGroup :: (Eq k) => (a -> k) -> [(k, [a])] -> a -> [(k, [a])]
addToGroup f groups x =
    let key = f x
    in insertIntoGroups key x groups
    
-- найти группу с нужным ключом и положить туда x
insertIntoGroups :: (Eq k) => k -> a -> [(k, [a])] -> [(k, [a])]
insertIntoGroups key x [] = [(key, [x])]
insertIntoGroups key x (group:rest) =
    let (groupKey, groupElems) = group
    in if key == groupKey
        then (groupKey, groupElems ++ [x]) : rest
        else group : insertIntoGroups key x rest