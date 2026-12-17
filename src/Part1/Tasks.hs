module Part1.Tasks where

import Util(notImplementedYet)
import Data.List (sort)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = go 1 y y
  where
    k = round (x / (2 * pi))
    y = x - fromIntegral k * 2 * pi
    go n term total
      | abs term < 1e-6 = total
      | otherwise = go (n + 1) next (total + next)
          where next = term * (-y^2) / (2*n * (2*n+1))
            

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = go 1 1 1
  where
    k = round (x / (2 * pi))
    y = x - fromIntegral k * 2 * pi
    go n term total
      | abs term < 1e-6 = total
      | otherwise = go (n + 1) next (total + next)
          where next = term * (-y^2) / ((2*n-1) * 2*n)

-- myCos x = mySin (pi/2 - x)

-- isDivisibleBy_d :: Integer -> Integer -> Bool
-- isDivisibleBy_d n d = d /= 0 && n `mod` d == 0

-- myGCD :: Integer -> Integer -> Integer
-- myGCD x y = go a b d
--   where
--     a = abs x
--     b = abs y
--     d = min a b
--     go a b d
--       | a == 0 = b
--       | b == 0 = a
--       | d <= 1 = 1
--       | isDivisibleBy_d a d && isDivisibleBy_d b d = d
--       | otherwise = go a b (max a b - min a b)

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD x y = go a b
  where
    a = abs x
    b = abs y
    go a b
      | b == 0 = a
      | otherwise = go b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect dd mm yyyy
  | mm < 1 || mm > 12 || dd < 1 || dd > 31 = False
  -- високосный февраль
  | isLeapYear && mm == 2 && dd <= 29 = True
  -- невисокосный февраль
  | mm == 2 && dd <= 28 = True
  -- Остальные месяцы
  | mm `elem` [1, 3, 5, 7, 8, 10, 12] && dd <= 31 = True
  | mm `elem` [4, 6, 9, 11] && dd <= 30 = True
  -- всё оставшееся не подходит
  | otherwise = False
    where
      isLeapYear = 
        yyyy `mod` 400 == 0 
        || yyyy `mod` 4 == 0 && yyyy `mod` 100 /= 0

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x y = go x y total
  where
    total = 1
    go a n total
      | n <= 0 = total
      | otherwise = go a (n-1) (total * a) 

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x = go d
  where
    d = 2
    go d
      | x < 2 = False
      | d * d > x = True
      | x `mod` d == 0 = False
      | otherwise = go (d + 1)

type Point2D = (Double, Double)

edge :: Point2D -> Point2D -> Double
edge (x1, y1) (x2, y2) = x1*y2 - x2*y1

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
--shapeArea points = notImplementedYet
shapeArea points = abs (
                        sum (zipWith edge points points_shifted)
                        ) / 2
  where
    points_shifted = drop 1 points ++ take 1 points

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | a + b <= c = -1
  | a + c <= b = -1
  | b + c <= a = -1
  | otherwise = go (sort [a, b, c])
  where
    go [other1, other2, longest]
      | abs (lhs - rhs) <= eps * max lhs rhs = 2
      | lhs > rhs = 0
      | otherwise = 1 
      where
        lhs = longest^2
        rhs = other1^2 + other2^2
        eps = 1e-10
