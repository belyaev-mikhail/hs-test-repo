module Part1.Tasks where

import Util (notImplementedYet)

eps :: Double
eps = 1e-6

taylor :: (Integer -> Double) -> Double
taylor f = sum $ takeWhile (\term -> abs term >= eps) $ map (\i -> f i) [0 ..]

-- вспомогалка для приведения x в [-pi, pi]
reduceX :: Double -> Double
reduceX x = x - 2 * pi * fromIntegral (round (x / (2 * pi)))

factorial :: Integer -> Integer
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x =
  let sinTerm i = (-1) ^ i * reduceX x ^ (2 * i + 1) / fromIntegral (factorial $ 2 * i + 1)
   in taylor sinTerm

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x =
  let cosTerm i = (-1) ^ i * reduceX x ^ (2 * i) / fromIntegral (factorial $ 2 * i)
   in taylor cosTerm

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD l 0 = abs l
myGCD l r = myGCD r (mod l r)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y
  | m < 1 || m > 12 = False
  | otherwise = d >= 1 && d <= daysInMonth
  where
    leap = mod y 400 == 0 || (mod y 4 == 0 && mod y 100 /= 0)
    daysInMonth
      | m == 2 = if leap then 29 else 28
      | elem m [4, 6, 9, 11] = 30
      | otherwise = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x 0 = 1
myPow x p =
  let x' = myPow x (div p 2)
   in x' * x' * (if mod p 2 == 0 then 1 else x)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = all (\i -> n `mod` i /= 0) $ takeWhile (\i -> i * i <= n) [2 ..]

type Point2D = (Double, Double)

-- рассчитайте площадь многугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
-- shapeArea points = notImplementedYet
shapeArea [] = 0.0
shapeArea points =
  let pointPairs = zip points (tail points ++ [head points])
   in 0.5 * abs (sum $ map (\((x1, y1), (x2, y2)) -> x1 * y2 - x2 * y1) pointPairs)

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | a <= 0 || b <= 0 || c <= 0 = -1
  | a + b <= c || a + c <= b || b + c <= a = -1
  | z2 > x2y2 = 0
  | z2 < x2y2 = 1
  | otherwise = 2
  where
    z = maximum [a, b, c]
    z2 = z * z
    x2y2 = a * a + b * b + c * c - z * z
