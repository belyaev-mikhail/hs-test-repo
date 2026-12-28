{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}

module Part6.Tasks where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import Util (notImplementedYet)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
  }
  deriving (Show, Eq)

type Coord = (Int, Int)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  sizeMx :: mx -> Coord
  zeroMx :: Coord -> mx
  setMx :: mx -> Coord -> Int -> mx
  getMx :: mx -> Coord -> Int

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
validCoord :: (Matrix m) => m -> Coord -> Bool
validCoord mx (j, i) = j >= 0 && j < w && i >= 0 && i < h
  where
    (w, h) = sizeMx mx

instance Matrix Int where
  sizeMx :: Int -> Coord
  sizeMx _ = (1, 1)
  zeroMx :: Coord -> Int
  zeroMx _ = 0
  setMx :: Int -> Coord -> Int -> Int
  setMx mx coord x
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = x
  getMx :: Int -> Coord -> Int
  getMx mx coord
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = mx

instance Matrix [[Int]] where
  sizeMx :: [[Int]] -> Coord
  sizeMx mx = (maybe 0 (\lst -> length lst) $ listToMaybe mx, length mx) -- w h, let's just pretend that all lists are always equal in size
  zeroMx :: Coord -> [[Int]]
  zeroMx (w, h) = replicate h $ replicate w 0
  setMx :: [[Int]] -> Coord -> Int -> [[Int]]
  setMx mx coord x
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = zipWith (\i' -> zipWith (\j' x' -> if (j', i') == coord then x else x') [0 ..]) [0 ..] mx
  getMx :: [[Int]] -> Coord -> Int
  getMx mx coord@(j, i)
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = (mx !! i) !! j

instance Matrix (SparseMatrix Int) where
  sizeMx :: SparseMatrix Int -> Coord
  sizeMx mx = (sparseMatrixWidth mx, sparseMatrixHeight mx)
  zeroMx :: Coord -> SparseMatrix Int
  zeroMx (w, h) = SparseMatrix {sparseMatrixWidth = w, sparseMatrixHeight = h, sparseMatrixElements = mempty}
  setMx :: SparseMatrix Int -> Coord -> Int -> SparseMatrix Int
  setMx mx coord x
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = mx {sparseMatrixElements = Map.insert coord x (sparseMatrixElements mx)}
  getMx :: SparseMatrix Int -> Coord -> Int
  getMx mx coord
    | not (validCoord mx coord) = error "index out of bounds"
    | otherwise = Map.findWithDefault 0 coord (sparseMatrixElements mx)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = foldl (\mx i -> setMx mx (i, i) 1) (zeroMx (w, w)) [0 .. w - 1]

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = zeroMx (w, h)

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix a b
  | wa /= hb = error "incompatible matrix sizes"
  | otherwise = foldl (\mx coord -> calcSetMult mx coord) baseMx newMxCoords
  where
    (wa, ha) = sizeMx a
    (wb, hb) = sizeMx b
    baseMx = zero wb ha
    newMxCoords = [(j, i) | i <- [0 .. ha - 1], j <- [0 .. wb - 1]]
    calcSetMult mx (j, i) = setMx mx (j, i) $ sum [getMx a (k, i) * getMx b (j, k) | k <- [0 .. wa - 1]]

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant mx
  | w /= h = error "determinant of non-square matrices is not defined"
  | w == 0 = 1
  | w == 1 = getMx mx (0, 0)
  | otherwise =
      sum
        [ (-1) ^ j * getMx mx (j, 0) * determinant (minorMx mx (j, 0))
        | j <- [0 .. w - 1]
        ]
  where
    (w, h) = sizeMx mx

    minorMx :: (Matrix m) => m -> Coord -> m
    minorMx mx' (j, i) =
      foldl
        ( \newMx (j', i') ->
            setMx newMx (j', i') $
              getMx mx' (if j' < j then j' else j' + 1, if i' < i then i' else i' + 1)
        )
        baseMx
        mxCoords
      where
        (w', h') = sizeMx mx'
        baseMx = zero (w' - 1) (h' - 1)
        mxCoords = [(j, i) | i <- [0 .. h' - 2], j <- [0 .. w' - 2]]
