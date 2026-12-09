{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Data.Map (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  toSparse :: mx -> SparseMatrix Int
  fromSparse :: SparseMatrix Int -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  toSparse x = SparseMatrix 1 1 entries
    where
      entries
        | x == 0 = Map.empty
        | otherwise = Map.singleton (0, 0) x

  fromSparse (SparseMatrix 1 1 entries) =
    Map.findWithDefault 0 (0, 0) entries
  fromSparse _ = error "Int represents a 1x1 matrix"

instance Matrix [[Int]] where
  toSparse = listsToSparse
  fromSparse matrix
    | sparseMatrixHeight matrix == 0 && sparseMatrixWidth matrix > 0 =
        error "A list of rows cannot represent a nonzero width without rows"
    | otherwise = sparseToLists matrix

instance Matrix (SparseMatrix Int) where
  toSparse = id
  fromSparse = id

fromLists :: (Matrix m) => [[Int]] -> m
fromLists = fromSparse . listsToSparse

toLists :: (Matrix m) => m -> [[Int]]
toLists = sparseToLists . toSparse

listsToSparse :: [[Int]] -> SparseMatrix Int
listsToSparse rows
  | not (rectangular w rows) = error "Ragged matrix"
  | otherwise = SparseMatrix w (length rows) (Map.fromDistinctAscList entries)
  where
    w = rowWidth rows
    entries =
      [ ((i, j), x)
      | (i, row) <- zip [0 ..] rows,
        (j, x) <- zip [0 ..] row,
        x /= 0
      ]

sparseToLists :: SparseMatrix Int -> [[Int]]
sparseToLists (SparseMatrix w h entries) =
  [ [Map.findWithDefault 0 (i, j) entries | j <- [0 .. w - 1]]
  | i <- [0 .. h - 1]
  ]

rowWidth :: [[Int]] -> Int
rowWidth [] = 0
rowWidth (row : _) = length row

rectangular :: Int -> [[Int]] -> Bool
rectangular w = all (\row -> length row == w)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w
  | w < 0 = error "Negative matrix size"
  | otherwise = fromSparse (SparseMatrix w w diagonal)
  where
    diagonal = Map.fromDistinctAscList [((i, i), 1) | i <- [0 .. w - 1]]

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h
  | w < 0 || h < 0 = error "Negative matrix size"
  | otherwise = fromSparse (SparseMatrix w h Map.empty)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix l r
  | leftWidth /= rightHeight = error "Incompatible matrix sizes"
  | otherwise = fromSparse (SparseMatrix rightWidth leftHeight entries)
  where
    SparseMatrix leftWidth leftHeight leftEntries = toSparse l
    SparseMatrix rightWidth rightHeight rightEntries = toSparse r
    rightRows = nonZeroRows rightEntries
    entries = Map.filter (/= 0) (Map.foldlWithKey' addLeftEntry Map.empty leftEntries)
    addLeftEntry result (i, k) x
      | x == 0 = result
      | otherwise = case Map.lookup k rightRows of
          Nothing -> result
          Just row -> Map.foldlWithKey' (addProduct i x) result row

    addProduct i x result j y = Map.insertWith (+) (i, j) (x * y) result

nonZeroRows :: Map (Int, Int) Int -> Map Int (Map Int Int)
nonZeroRows entries =
  Map.fromListWith
    Map.union
    [ (i, Map.singleton j x)
    | ((i, j), x) <- Map.toList entries,
      x /= 0
    ]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant mx
  | w /= h = error "Expected a square matrix"
  | Map.size rows < h = 0
  | otherwise = det (Map.elems rows) (Set.fromDistinctAscList [0 .. w - 1])
  where
    SparseMatrix w h entries = toSparse mx
    rows = nonZeroRows entries
    det [] _ = 1
    det (row : rest) columns =
      sum
        [ sign position * x * det rest (Set.delete j columns)
        | (j, x) <- Map.toList row,
          Just position <- [Set.lookupIndex j columns]
        ]

    sign position = if even position then 1 else -1
