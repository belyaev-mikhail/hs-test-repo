module Part1.Tasks where

import Util(notImplementedYet)
import Numeric.Natural

-- факториал (для вычисления синуса и косинуса по формуле Тейлора)
-- https://en.wikipedia.org/wiki/Factorial - для не отрицательных чиселок по википедии
factorial :: Natural -> Natural
factorial 0 = 1
factorial n = n * factorial (n - 1)
-- ряд Тейлора оказывается норм работает только на маленьких числах, пользуемся тем
-- что sin x = sin (x +/- 2 * pi)
normalizeAngle :: Double -> Double
normalizeAngle x = 
    let period = 2 * pi
    in x - period * fromIntegral(floor(x / period))

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = mySinRecursive (50) (normalizeAngle(x))

mySinRecursive :: Natural -> Double -> Double
mySinRecursive base x = 
    if (base < 1)
        then 0
        else 
            let powerLeft = 4 * (base - 1) + 1
                powerRigt = 4 * (base - 1) + 3
                syllableLeft = x ** fromIntegral(powerLeft) / fromIntegral(factorial(powerLeft))
                syllableRight = x ** fromIntegral(powerRigt) / fromIntegral(factorial (powerRigt))
            in  
                mySinRecursive (base - 1) x + syllableLeft - syllableRight

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = myCosRecursive (50) (normalizeAngle(x))

myCosRecursive :: Natural -> Double -> Double
myCosRecursive base x =
    if (base < 1)
        then 0
        else 
            let powerLeft = 4 * (base - 1)
                powerRight = 4 * (base - 1) + 2
                syllableLeft = x ** fromIntegral(powerLeft) / fromIntegral(factorial(powerLeft))
                syllableRight = x ** fromIntegral(powerRight) / fromIntegral(factorial(powerRight))
            in
                myCosRecursive (base - 1) x + syllableLeft - syllableRight 

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = myPositiveGCD (abs a) (abs b)

myPositiveGCD :: Integer -> Integer -> Integer
myPositiveGCD a 0 = a
myPositiveGCD 0 b = b
myPositiveGCD a b = 
    if (a > b)
        then myPositiveGCD (a `mod` b) b
        else myPositiveGCD a (b `mod` a)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = 
    month >= 1 
    && month <= 12 
    && day >= 1
    && day <= daysInMonth month year

daysInMonth :: Integer -> Integer -> Integer 
daysInMonth month year
    | month == 2 = if isLeapYear year then 29 else 28
    | month == 4 || month == 6 || month == 9 || month == 11 = 30
    | otherwise = 31


isLeapYear :: Integer -> Bool
isLeapYear year =
    year `mod` 400 == 0
    || (year `mod` 4 == 0 && year `mod` 100 /= 0)


-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x 0 = 1
myPow x pow = x * (myPow(x) (pow - 1))

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime number = isPrimeCheck number (number - 1)

isPrimeCheck :: Integer -> Integer -> Bool
isPrimeCheck number 1 = True
isPrimeCheck number checker = (number `mod` checker) /= 0 && isPrimeCheck number (checker - 1)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
--S = 1/2 * |SUM (xi * yi+1 - xi+1 * yi)|

shapeArea :: [Point2D] -> Double
shapeArea list = abs (sum (map edgeContribution pairs)) / 2
    where 
        pairs = createListOfNeighboars list
        edgeContribution ((x1, y1), (x2, y2)) = x1 * y2 - x2 * y1
        
--создаем список в котором каждый элемент это кортеж с соседними точками
--чтобы легко посчитать сумму
createListOfNeighboars :: [Point2D] -> [(Point2D, Point2D)]
createListOfNeighboars list = 
    let left = list
        right = (tail list) ++ [head list]
    in zip left right

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c =
    if not (a > 0 && b > 0 && c > 0)
        then -1
        else if not (a + b > c && a + c > b && b + c > a)
            then -1
            else if a2 + b2 == c2 || a2 + c2 == b2 || b2 + c2 == a2
                then 2
                else if a2 + b2 < c2 || a2 + c2 < b2 || b2 + c2 < a2
                    then 0
                    else 1
  where
    a2 = a * a
    b2 = b * b
    c2 = c * c
    
