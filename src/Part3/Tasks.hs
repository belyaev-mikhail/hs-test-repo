module Part3.Tasks where

import           Data.Function      ((&))
import           Data.List          (maximumBy, nub)
import           Data.List.NonEmpty (NonEmpty ((:|)), group, groupWith, head)
import           Data.Map           (Map, empty, foldrWithKey, insertWith,
                                     toList)
import           Data.Ord           (comparing)
import           Data.Set           (elems, fromAscList)
import           Util               (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = (f n): (finc f $ n + 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x:(ff f (f x))

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq xs = (xs >>= digits)
    & countElems
    & maybeMaximumWith snd . toList
    & maybe 0 fst


digits :: Int -> [Int]
digits n = let
    (r, d) = fmap abs $ quotRem n 10
    in d:(if d == n then [] else digits r)


countElems :: Ord a => [a] -> Map a Int
countElems = foldr (\x -> insertWith (+) x 1) empty

maybeMaximumWith :: Ord k => (a -> k) -> [a] -> Maybe a
maybeMaximumWith _ [] = Nothing
maybeMaximumWith f xs = Just $ maximumBy (comparing f) xs

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq = nub

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f = foldr (\x -> ins x $ f x) []

ins :: (Eq k) => a -> k -> [(k, [a])] -> [(k, [a])]
ins a k [] = [(k, [a])]
ins a k (old@(oldK, oldList):xs)
    | oldK == k = (k, a:oldList) : xs
    | otherwise = old : (ins a k xs)
