module Part1.Tasks where

import Util(notImplementedYet)


-- синус числа (формула Тейлора)
mySin :: Double -> Double

mySin x = 
    let twoPi = 2 * pi
        x' = x - twoPi * fromIntegral (round (x / twoPi) :: Integer)
    in x' - (x' ^ 3) / 6 + (x' ^ 5) / 120 - (x' ^ 7) / 5040 + (x' ^ 9) / 362880 - (x' ^ 11) / 39916800 + (x' ^ 13) / 6227020800

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x =
    let twoPi = 2 * pi
        x' = x - twoPi * fromIntegral (round (x / twoPi) :: Integer)
    in 1 - (x' ^ 2) / 2 + (x' ^ 4) / 24 - (x' ^ 6) / 720 + (x' ^ 8) / 40320 - (x' ^ 10) / 3628800 + (x' ^ 12) / 479001600 - (x' ^ 14) / 87178291200


-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b =
       if (a /= 0) && (b /= 0) then if (abs a) > (abs b) then myGCD (a `mod` b) b else myGCD a (b `mod` a) else abs (a + b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect a b c = if a <= 0 || b <= 0 || c <= 0 then False
              else if b > 12 then False
              else if (b `elem` [1, 3, 5, 7, 8, 10, 12] && a > 31) then False
              else if (b `elem` [4, 6, 9, 11] && a > 30) then False
              else if ((c `mod` 4 == 0 && c `mod` 100 /= 0) || c `mod` 400 == 0) then a <= 29 else a <= 28

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow _ 0 = 1
myPow 1 _ = 1
myPow n p = n * myPow n (p - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x = 
    let doPrime x' d = if x' <= d then True else if x' `mod` d == 0 then False else doPrime x' (d + 1)
    in if x == 1 then False else doPrime x 2


type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
--shapeArea points = notImplementedYet
shapeArea points = 
    let xList = [fst p | p <- points]
        yList = [snd p | p <- points]
        zippedXLead = sum (zipWith (*) (drop 1 xList) yList)        
        zippedYLead = sum (zipWith (*) xList (drop 1 yList))
        xLast = last xList * head yList
        yLast = last yList * head xList
    in 0.5 * abs (zippedYLead + xLast - zippedXLead - yLast)

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c =
    let a' = min a (min b c)
        c' = max a (max b c)
        b' = (a + b + c) - a' - c'
    in
        if a <= 0 || b <= 0 || c <= 0 || (a' + b' < c') then -1
        else let cat = a' ^ 2 + b' ^ 2
                 hypot = c' ^ 2
             in if cat == hypot then 2
                else if cat > hypot then 1
                else 0

