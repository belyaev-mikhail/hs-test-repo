module Part1.Tasks where

import           GHC.Float (int2Double)
import           Util      (notImplementedYet)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
-- mySin x = sum (takeWhile (\x -> abs x > 1e-10) allSummits)
-- mySin number = sum (takeWhile (\it -> abs it > 1e-10) allSummits)
--     where
--         x = number - 2 * pi * fromIntegral (round (number / (2*pi)))
--         nextSummitMultiplier n = let
--             divider = (2 * n + 2) * (2 * n + 3)
--             in (x * x / (fromInteger divider))
--         nextSummit (prev, n) = (-prev * (nextSummitMultiplier n), n + 1)
--         allSummits = map (\(x, _) -> x) $ iterate nextSummit (x, 0)
mySin = impl . periodicReduce
    where
        impl x = let
            sinSummitCoef n = (x * x / (fromInteger $ (2 * n + 2) * (2 * n + 3)))
            in taylorImpl sinSummitCoef x

periodicReduce number = number - 2 * pi * fromIntegral (round (number / (2*pi)))

data TaylorTerm = TaylorTerm Double Integer

taylorNext newFun (TaylorTerm x n) = TaylorTerm (newFun x n) (n + 1)

taylorImpl :: (Integer -> Double) -> Double -> Double
taylorImpl summitCoef startValue = sum (takeWhile (\it -> abs it > 1e-10) allSummits)
    where
        nextSummit = taylorNext (\prev n -> (-prev * (summitCoef n)))
        allSummits = map (\(TaylorTerm it _) -> it) $ iterate nextSummit (TaylorTerm startValue 0)

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos = impl . periodicReduce
    where
        impl x = let
            cosSummitCoef n = (x * x / (fromInteger $ (2 * n + 1) * (2 * n + 2)))
            in taylorImpl cosSummitCoef 1

dividesBy a b = a `mod` b == 0

isEven x = x `dividesBy` 2
isOdd x = not $ isEven x

-- Был выбран двоичный алгоритм евклида(был взят отсюда https://neerc.ifmo.ru/wiki)
-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = myGCDImpl (abs a) (abs b)
myGCDImpl a b
    | a == b || b == 0 = a
    | a == 0 = b
    | isEven a && isEven b = 2 * (myGCD (a `quot` 2) (b `quot` 2))
    | isEven a && isOdd b = myGCD (a `quot` 2) b
    | isEven b = myGCD a (b `quot` 2)
    | a > b = myGCD ((a - b) `quot` 2) b
    | otherwise = myGCD ((b - a) `quot` 2) a

isLeapYear year = ((year `dividesBy` 4) && (not $ year `dividesBy` 100)) || year `dividesBy` 400

maxDays 1 _     = 31
maxDays 2 True  = 29
maxDays 2 False = 28
maxDays 3 _     = 31
maxDays 4 _     = 30
maxDays 5 _     = 31
maxDays 6 _     = 30
maxDays 7 _     = 31
maxDays 8 _     = 31
maxDays 9 _     = 30
maxDays 10 _    = 31
maxDays 11 _    = 30
maxDays 12 _    = 31

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = year >= 0 && isValidMonth && isValidDay
    where
        isValidMonth = 1 <= month && month <= 12
        isValidDay = 1 <= day && day <= (maxDays month $ isLeapYear year)

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x degree
    | degree == 0 = 1
    | degree == 1 = x
    | isEven degree = let it = myPow x (degree `quot` 2) in it * it
    | otherwise = (myPow x (degree - 1)) * x

candidates :: [Integer]
candidates = do
    x <- [5, 11..]
    [x, x + 2]

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n
    | n <= 1 = False
    | n <= 3 = True
    | n `dividesBy` 2 = False
    | n `dividesBy` 3 = False
    | otherwise = all (not . dividesBy n) $ takeWhile (\i -> i * i <= n) candidates

type Point2D = (Double, Double)

det ((x1, y1),(x2, y2)) = x1 * y2 - x2 * y1

cyclicalShiftLeft :: [a] -> [a]
cyclicalShiftLeft []     = []
cyclicalShiftLeft (x:xs) = xs ++ [x]


gaussPairs :: [a] -> [(a, a)]
gaussPairs xs = zip xs $ cyclicalShiftLeft xs

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
--shapeArea points = notImplementedYet
shapeArea points = (abs finalSum) / 2.0
    where finalSum = sum $ map det $ gaussPairs points

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c = if m >= r then -1 else decide $ pythagorasDiff a b c
    where
        m = max3 a b c
        r = a + b + c - m
        decide x2
            | x2 < 0 = 0
            | x2 == 0 = 2
            | x2 > 0 = 1
max3 a b c = max a $ max b c

pythagorasDiff a b c = a * a + b * b + c * c - 2 * maxx*maxx where
    maxx = max3 a b c
