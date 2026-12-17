{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

--import Util (notImplementedYet)
import Data.Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    dims :: mx -> (Int, Int)
    element :: mx -> Int -> Int -> Int
    from :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    dims _ = (1, 1)
    element x 0 0 = x
    element _ _ _ = 0
    from w h f = if w == 1 && h == 1 then f 0 0 else error "Int can only be 1x1"

instance Matrix [[Int]] where
    dims xxs = (length (head xxs), length xxs)
    element xxs r c = (xxs !! r) !! c
    from w h f = [[f r c | c <- [0..w-1]] | r <- [0..h-1]]

instance Matrix (SparseMatrix Int) where
    dims sm = (sparseMatrixWidth sm, sparseMatrixHeight sm)
    element sm r c = findWithDefault 0 (r, c) (sparseMatrixElements sm)
    from w h f = SparseMatrix w h (fromList [ ((r, c), v) | r <- [0..h-1], c <- [0..w-1], let v = f r c, v /= 0 ])

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = from w w (\r c -> if r == c then 1 else 0)
-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = from w h (\_ _ -> 0)
-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b = if aw /= bh
                     then error "dimension mismatch"
                     else from bw ah (\r c -> sum [element a r k * element b k c | k <- [0..aw-1]])
                     where (aw, ah) = dims a
                           (bw, bh) = dims b
-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m
  | w /= h = error "not square"
  | w == 0 = 1
  | w == 1 = element m 0 0
  | otherwise = sum [ (-1)^c * element m 0 c * determinant (minor 0 c) | c <- [0..w-1]]
    where
        (w, h) = dims m
        minor :: Int -> Int -> [[Int]]
        minor r0 c0 = [[ element m (if r >= r0 then r+1 else r) (if c >= c0 then c+1 else c) | c <- [0..w-2]] | r <- [0..h-2]]
