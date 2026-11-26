module Part1.Tasks where

import Data.List (sort)

normalizeAngle :: Double -> Double
normalizeAngle x = x - 2 * pi * fromInteger (round (x / (2 * pi)))

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin v = sum (
  map 
    (\n -> (-1) ^ n * (normalizeAngle v) ^ (2 * n + 1) / fromInteger (product [1 .. 2 * n + 1])) 
    [0 .. 19]
  )

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos v = sum (
  map
    (\n -> (-1) ^ n * (normalizeAngle v) ^ (2 * n) / fromInteger (product [1 .. 2 * n])) 
    [0 .. 19]
  )

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = myGCD' (abs a) (abs b)
  where
    myGCD' a 0 = a
    myGCD' a b = myGCD' b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth month
  where
    isLeap = (year `mod` 4 == 0 && year `mod` 100 /= 0) || year `mod` 400 == 0

    daysInMonth :: Integer -> Integer
    daysInMonth 2 = if isLeap then 29 else 28
    daysInMonth 4 = 30
    daysInMonth 6 = 30
    daysInMonth 9 = 30
    daysInMonth 11 = 30
    daysInMonth _ = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x n
  | n < 0     = -1
  | n == 0    = 1
  | otherwise = x * (myPow x (n - 1))

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n
  | n < 2     = False
  | otherwise = all (\d -> n `mod` d /= 0) [2..(n - 1)]

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points@(p:ps) = abs (shapeArea' (points ++ [p])) / 2
    where
      shapeArea' ((x1, y1) : (x2, y2) : ps') = x1 * y2 - x2 * y1 + shapeArea' ((x2, y2) : ps')
      shapeArea' _ = 0

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | x <= 0 || x + y <= z  = -1
  | x * x + y * y == z * z = 2
  | x * x + y * y > z * z  = 1
  | otherwise              = 0
  where
    (x : y : z : _) = sort [a, b, c]
