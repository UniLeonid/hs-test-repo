{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map (Map, fromList, findWithDefault)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  width :: mx -> Int
  height :: mx -> Int
  at :: mx -> Int -> Int -> Int
  generate :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  width _ = 1
  height _ = 1
  at x 0 0 = x
  generate 1 1 f = f 0 0

instance Matrix [[Int]] where
  width [] = 0
  width (row : _) = length row
  height = length
  at m i j = m !! i !! j
  generate w h f = map (\i -> map (\j -> f i j) [0..(w - 1)]) [0..(h - 1)]

instance Matrix (SparseMatrix Int) where
  width = sparseMatrixWidth
  height = sparseMatrixHeight
  at m i j = findWithDefault 0 (i, j) (sparseMatrixElements m)
  generate w h f = SparseMatrix w h (fromList (filter (\(_, v) -> v /= 0) cells))
    where
      row i = map (\j -> ((i, j), f i j)) [0..w - 1]
      cells = concatMap row [0..h - 1]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = generate w w (\i j -> if i == j then 1 else 0)

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = generate w h (\_ _ -> 0)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b
  | width a == height b = generate (width b) (height a) cell
  | otherwise           = error "width1 is not equal to height2"
  where
    cell i j = sum (map (\k -> (at a i k) * (at b k j)) [0..(width a - 1)])

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m
  | width m == height m = determinant' (map (\i -> (map (\j -> at m i j) [0..(n - 1)])) [0..(n - 1)])
  | otherwise           = error "matrix must be square"
  where
    n = width m
    determinant' [] = 1
    determinant' (row:rows) = sum (
      map
        (\(j, x) -> (if even j then 1 else -1) * x * determinant' (map (dropAt j) rows))
        (filter (\(_, x) -> x /= 0) (zip [0..] row))
      )
    dropAt j xs = take j xs ++ drop (j + 1) xs
