module Part1.Tasks where

myFact :: (Ord t, Num t) => t -> t
myFact = 
  go 1 where 
    go acc i = if i <= 1 
      then acc 
      else 
        let acc' = acc * i in acc' `seq` go acc' (i - 1)

normArg :: (RealFrac a, Floating a) => a -> a
normArg x =
  x - fromIntegral (floor (x / (2 * pi))) * 2 * pi

normArgSin :: (RealFrac a, Floating a) => a -> a
normArgSin x 
  | n <= pi / 2     = n
  | n <= 3 * pi / 2 = pi - n 
  | otherwise       = n - 2 * pi 
  where n = normArg x

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = 
  acc 1 0 where
    acc i res = 
      if i >= 20
      then res
      else acc (i + 2) (res + (((-1) ^ (i `div` 2)) * normArgSin x ^ i / fromIntegral (myFact i)))

normArgCos :: (RealFrac a, Floating a) => a -> a
normArgCos x 
  | n <= pi   = n
  | otherwise = 2 * pi - n 
  where n = normArg x

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = 
  acc 0 0 where
    acc i res = 
      if i >= 20
      then res
      else acc (i + 2) (res + (((-1) ^ (i `div` 2)) * normArgCos x ^ i / fromIntegral (myFact i)))

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD x y
  | abs j == 0 = i
  | otherwise  = myGCD j (i `mod` j)
  where i = abs x 
        j = abs y

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year
  | month < 1 || month > 12 = False
  | day < 1 || day > daysInMonth = False
  | otherwise = True
  where
    isLeap = (year `mod` 4 == 0 && year `mod` 100 /= 0) || (year `mod` 400 == 0)
    daysInMonth
      | month == 2    = if isLeap then 29 else 28
      | month `elem` [4, 6, 9, 11] = 30
      | otherwise     = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x = 
  acc 1 where 
    acc res pow 
      | pow == 0  = res 
      | otherwise = acc (res * x) (pow - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n
  | n < 2     = False
  | otherwise = null [d | d <- takeWhile (\d -> d * d <= n) [2..], n `mod` d == 0]

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points
  | length points < 3 = 0.0
  | otherwise = abs (sum $ zipWith shoelace points (drop 1 (cycle points))) / 2.0
  where
    shoelace (x1, y1) (x2, y2) = x1 * y2 - x2 * y1

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | x <= 0 || x + y <= z = -1
  | abs (x*x + y*y - z*z) < 1e-9 = 2
  | x*x + y*y < z*z = 0
  | otherwise = 1
  where
    x = minimum [a, b, c]
    z = maximum [a, b, c]
    y = a + b + c - x - z 
