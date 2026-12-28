module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f acc [] = acc
myFoldl f acc (h : t) = myFoldl f (f acc h) t

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f acc [] = acc
myFoldr f acc (h : t) = f h (myFoldr f acc t)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f [] = []
myMap f xs = myFoldr (\x acc -> f x : acc) [] xs

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f xs = myFoldr (\x acc -> f x ++ acc) [] xs

myConcat :: [[a]] -> [a]
myConcat l = myFoldl (\acc l' -> acc ++ l') [] l

myReverse :: [a] -> [a]
myReverse l = myFoldl (\acc elem -> elem : acc) [] l

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p l = myFoldr (\elem acc -> if p elem then elem : acc else acc) [] l

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p l =
  myFoldr (\x (yes, no) -> if p x then (x : yes, no) else (yes, x : no)) ([], []) l
