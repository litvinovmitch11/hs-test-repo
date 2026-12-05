{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
module Part6.Tasks where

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
  fromLists :: [[Int]] -> mx
  toLists :: mx -> [[Int]]

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  toLists :: Int -> [[Int]]
  toLists x = [[x]]
  fromLists :: [[Int]] -> Int
  fromLists [[x]] = x
  fromLists _ = error "Int represents a 1x1 matrix"

instance Matrix [[Int]] where
  toLists :: [[Int]] -> [[Int]]
  toLists = id
  fromLists :: [[Int]] -> [[Int]]
  fromLists = id

instance Matrix (SparseMatrix Int) where
  fromLists :: [[Int]] -> SparseMatrix Int
  fromLists rows
    | not (rectangular w rows) = error "Ragged matrix"
    | otherwise = SparseMatrix w (length rows) (fromList entries)
    where
      w = rowWidth rows
      entries = [ ((i, j), x)
                | (i, row) <- zip [0 ..] rows
                , (j, x) <- zip [0 ..] row
                , x /= 0
                ]

  toLists :: SparseMatrix Int -> [[Int]]
  toLists (SparseMatrix w h elements) =
    [ [findWithDefault 0 (i, j) elements | j <- [0 .. w - 1]]
    | i <- [0 .. h - 1]
    ]

rowWidth :: [[Int]] -> Int
rowWidth [] = 0
rowWidth (row:_) = length row

rectangular :: Int -> [[Int]] -> Bool
rectangular w = all (\row -> length row == w)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w
  | w < 0 = error "Negative matrix size"
  | otherwise = fromLists [[if i == j then 1 else 0 | j <- indices] | i <- indices]
  where indices = [0 .. w - 1]

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h
  | w < 0 || h < 0 = error "Negative matrix size"
  | otherwise = fromLists (replicate h (replicate w 0))

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix l r
  | not (rectangular lw leftRows && rectangular rw rightRows) = error "Ragged matrix"
  | lw /= length rightRows = error "Incompatible matrix sizes"
  | otherwise = fromLists [[dot row col | col <- columns] | row <- leftRows]
  where
    leftRows = toLists l
    rightRows = toLists r
    lw = rowWidth leftRows
    rw = rowWidth rightRows
    columns = Prelude.foldr (zipWith (:)) (replicate rw []) rightRows
    dot row col = sum (zipWith (*) row col)

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant mx
  | length rows /= w || not (rectangular w rows) = error "Expected a square matrix"
  | otherwise = det rows
  where
    rows = toLists mx
    w = rowWidth rows

    det [] = 1
    det (row:rest) = sum [sign j * x * det (Prelude.map (removeColumn j) rest)
                        | (j, x) <- zip [0 ..] row]

    sign j = if even j then 1 else -1
    removeColumn j row = Prelude.take j row ++ Prelude.drop (j + 1) row

