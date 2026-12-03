{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import           Data.List (transpose)
import           Data.Map  (Map)
import qualified Data.Map  as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth    :: Int,
                                sparseMatrixHeight   :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Элементы, лежащие внутри матрицы и не равные нулю
validElements :: (Eq a, Num a) => SparseMatrix a -> Map (Int, Int) a
validElements (SparseMatrix w h elements) = Map.filterWithKey inside elements
    where inside (i, j) x = 0 <= i && i < h && 0 <= j && j < w && x /= 0

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    rowsCount    :: mx -> Int
    columnsCount :: mx -> Int
    eye  :: Int -> mx
    zero :: Int -> Int -> mx
    multiplyMatrix :: mx -> mx -> mx
    determinant :: mx -> Int

showDims :: Matrix mx => mx -> String
showDims m = show (rowsCount m) ++ "x" ++ show (columnsCount m)

whenMultipliable :: Matrix mx => mx -> mx -> r -> r
whenMultipliable a b result
    | columnsCount a == rowsCount b = result
    | otherwise = error ("Could not multiply matrices of size " ++ showDims a ++ " and " ++ showDims b)

whenSquare :: Matrix mx => mx -> r -> r
whenSquare m result
    | rowsCount m == columnsCount m = result
    | otherwise = error ("Matrix " ++ showDims m ++ " is not square. Can't take determinant")

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше

instance Matrix Int where
    rowsCount _    = 1
    columnsCount _ = 1
    eye 1 = 1
    eye w = error ("Int is a 1x1 matrix, can't create eye of size " ++ show w)
    zero 1 1 = 0
    zero w h = error ("Int is a 1x1 matrix, can't create zero of size " ++ show h ++ "x" ++ show w)
    multiplyMatrix = (*)
    determinant    = id

instance Matrix [[Int]] where
    rowsCount      = length
    columnsCount m = maximum (0 : map length m)
    eye w = checkSize "eye" w w [[if i == j then 1 else 0 | j <- [1 .. w]] | i <- [1 .. w]]
    zero w h = checkSize "zero" w h (replicate h (replicate w 0))
    multiplyMatrix a b = whenMultipliable a b
        [[sum (zipWith (*) row col) | col <- transpose (padded b)] | row <- padded a]
    determinant m = whenSquare m (laplace m)
        where
            laplace :: [[Int]] -> Int
            laplace []           = 1
            laplace (row : rest) = sum [(-1) ^ j * x * laplace (map (deleteAt j) rest) | (j, x) <- zip [0..] row]
            deleteAt j xs = take j xs ++ drop (j + 1) xs

-- Строки разной длины дополняются нулями до ширины матрицы
padded :: [[Int]] -> [[Int]]
padded m = [take w (row ++ repeat 0) | row <- m]
    where w = columnsCount m

instance Matrix (SparseMatrix Int) where
    rowsCount    = sparseMatrixHeight
    columnsCount = sparseMatrixWidth
    eye w = checkSize "eye" w w $ SparseMatrix w w (Map.fromList [((i, i), 1) | i <- [0 .. w - 1]])
    zero w h = checkSize "zero" w h $ SparseMatrix w h Map.empty
    multiplyMatrix a@(SparseMatrix aw h _) b@(SparseMatrix w bh _)
        | aw /= bh = error $ "Could not multiply matrices of size " ++ show h ++ "x" ++ show aw ++ " and " ++ show bh ++ "x" ++ show w
        | otherwise = SparseMatrix w h $ Map.filter (/= 0) $ Map.fromListWith (+) res
        where
            res = [((i, j), x * y) | ((i, k), x) <- Map.toList (validElements a), (j, y) <- Map.toList $ bRowAt k]
            bRowAt k = Map.findWithDefault Map.empty k $ sparseRows (validElements b)
    determinant m = whenSquare m (laplace m { sparseMatrixElements = validElements m })
        where
            laplace :: SparseMatrix Int -> Int
            laplace (SparseMatrix 0 _ _) = 1
            laplace mx = sum [(-1) ^ j * x * laplace (sparseMinor 0 j mx) | ((0, j), x) <- Map.toList (sparseMatrixElements mx)]

sparseMinor :: Int -> Int -> SparseMatrix a -> SparseMatrix a
sparseMinor i j (SparseMatrix w h elements) = SparseMatrix (w - 1) (h - 1) $ Map.fromList
    [((shift i r, shift j c), x) | ((r, c), x) <- Map.toList elements, r /= i, c /= j]
    where shift removed k = if k > removed then k - 1 else k

sparseRows :: Map (Int, Int) Int -> Map Int (Map Int Int)
sparseRows elements = Map.fromListWith Map.union [(i, Map.singleton j x) | ((i, j), x) <- Map.toList elements]

checkSize :: String -> Int -> Int -> r -> r
checkSize name w h result
    | w < 0 || h < 0 = error ("Can't create " ++ name ++ " matrix of negative size " ++ show h ++ "x" ++ show w)
    | otherwise      = result

