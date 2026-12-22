{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map (Map)
import qualified Data.Map.Strict as Map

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
    toSparse 0 = SparseMatrix 1 1 Map.empty
    toSparse x = SparseMatrix 1 1 (Map.singleton (0,0) x)
    fromSparse (SparseMatrix 1 1 es) = Map.findWithDefault 0 (0,0) es
    fromSparse _ = error "Wrong matrix size"

instance Matrix [[Int]] where
    toSparse [] = SparseMatrix 0 0 Map.empty
    toSparse rows@(first:_)
      | all ((== w) . length) rows = SparseMatrix w (length rows) entries
      | otherwise = error "Different row sizes"
      where
        w = length first
        entries = Map.fromList [((i,j), x) | (i,row) <- zip [0..] rows,
                                             (j,x) <- zip [0..] row, x /= 0]
    fromSparse (SparseMatrix w h es) =
        [[Map.findWithDefault 0 (i,j) es | j <- [0..w-1]] | i <- [0..h-1]]

instance Matrix (SparseMatrix Int) where
    toSparse = id
    fromSparse = id

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = fromSparse (SparseMatrix w w (Map.fromList [((i,i), 1) | i <- [0..w-1]]))

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = fromSparse (SparseMatrix w h Map.empty)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix left right
  | wa /= hb = error "Incompatible matrix dimensions"
  | otherwise = fromSparse (SparseMatrix wb ha (Map.filter (/= 0) products))
  where
    SparseMatrix wa ha a = toSparse left
    SparseMatrix wb hb b = toSparse right
    rightRows = Map.fromListWith (++) [(k, [(j,y)]) | ((k,j),y) <- Map.toList b]
    products = Map.fromListWith (+)
        [((i,j), x*y) | ((i,k),x) <- Map.toList a,
                        (j,y) <- Map.findWithDefault [] k rightRows]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant matrix
  | w /= h = error "w!=h"
  | otherwise = det (fromSparse sparse)
  where
    sparse@(SparseMatrix w h _) = toSparse matrix
    det :: [[Int]] -> Int
    det [] = 1
    det [[x]] = x
    det (row:rows) = sum [minor j x | (j,x) <- zip [0..] row, x /= 0]
      where
        minor j x = (if even j then x else -x) * det (map (remove j) rows)
        remove j xs = take j xs ++ drop (j + 1) xs


