{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Data.Map (Map)
import qualified Data.Map as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    matrixWidth :: mx -> Int
    matrixHeight :: mx -> Int
    -- Элемент по индексу (строка, столбец)
    matrixElem :: mx -> Int -> Int -> Int
    -- Собрать матрицу заданного размера по функции элемента
    matrixBuild :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    matrixWidth _ = 1
    matrixHeight _ = 1
    matrixElem x 0 0 = x
    matrixElem _ _ _ = 0
    matrixBuild _ _ f = f 0 0

instance Matrix [[Int]] where
    matrixWidth [] = 0
    matrixWidth (row:_) = length row
    matrixHeight = length
    matrixElem m i j = (m !! i) !! j
    matrixBuild w h f = [[f i j | j <- [0 .. w - 1]] | i <- [0 .. h - 1]]

instance Matrix (SparseMatrix Int) where
    matrixWidth = sparseMatrixWidth
    matrixHeight = sparseMatrixHeight
    matrixElem m i j = Map.findWithDefault 0 (i, j) (sparseMatrixElements m)
    matrixBuild w h f =
        SparseMatrix w h $
            Map.fromList
                [ ((i, j), value)
                | i <- [0 .. h - 1]
                , j <- [0 .. w - 1]
                , let value = f i j
                , value /= 0
                ]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = matrixBuild w w $ \i j -> if i == j then 1 else 0

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = matrixBuild w h $ \_ _ -> 0

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b =
    matrixBuild (matrixWidth b) (matrixHeight a) $ \i j ->
        sum [matrixElem a i k * matrixElem b k j | k <- [0 .. matrixWidth a - 1]]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m = det (matrixHeight m) m
    where
        det 1 mx = matrixElem mx 0 0
        det n mx =
            sum
                [ sign j * matrixElem mx 0 j * det (n - 1) (minor mx 0 j)
                | j <- [0 .. n - 1]
                ]
        sign j = if even j then 1 else -1

        minor mx row col =
            matrixBuild (matrixWidth mx - 1) (matrixHeight mx - 1) $ \i j ->
                matrixElem
                    mx
                    (if i >= row then i + 1 else i)
                    (if j >= col then j + 1 else j)
