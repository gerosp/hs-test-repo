module Part1.Tasks where
  
import Util(notImplementedYet)
import Data.List (sort)


normalizeX :: Double -> Double
normalizeX x = x - fromInteger (round (x / (2*pi))) * (2*pi)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = x' - x'^3/6 + x'^5/120 - x'^7/5040 + x'^9/362880 - x'^11/39916800
  where
    t = normalizeX x
    x' = signum t * min (abs t) (pi - abs t)
-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = mySin (pi/2 - normalizeX x)

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b   | b==0 = abs(a)
            | otherwise = myGCD b (a `mod` b )

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y = d >= 1 && d <= daysInMonth m y && isMonthCorrect m

daysInMonth m y
  | m == 2    = 28 + fromIntegral(fromEnum (isLeapYear y))
  | m `elem` [4,6,9,11] = 30
  | m `elem` [1,3,5,7,8,10,12] = 31
  | otherwise = 0

isLeapYear:: Integer->Bool
isLeapYear year = year `mod` 400 == 0 || (year `mod`4==0 && year `mod` 100 /=0)
isMonthCorrect:: Integer  -> Bool
isMonthCorrect month = 1<=month && month<=12
-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x p   | p<=0 = 1
            | p==1 = x
            | otherwise = x * (myPow x (p-1))

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = n >= 2 && all (\d -> n `mod` d /= 0) divisors
  where divisors = takeWhile (\d -> d*d <= n) [2..]

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea points@(first:rest) = abs (sum (zipWith cross points (rest ++ [first]))) / 2
  where cross (x1,y1) (x2,y2) = x1*y2 - y1*x2

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | x <= 0 || x + y <= z = -1
  | abs triag <= 1e-12 = 2
  | triag < 0 = 0
  | otherwise = 1
  where
    [x,y,z] = sort [a,b,c]
    triag = (x/z)^2 + (y/z)^2 - 1
