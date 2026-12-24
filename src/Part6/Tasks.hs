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

    transpose :: mx -> mx
    transpose m = fromSparse (transpose (toSparse m))

    minor :: Int -> Int -> mx -> mx
    minor row col m = fromSparse (minor row col (toSparse m))

    add :: mx -> mx -> mx
    add a b = fromSparse (add (toSparse a) (toSparse b))

    multiply :: mx -> mx -> mx
    multiply a b = fromSparse (multiply (toSparse a) (toSparse b))

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    toSparse 0 = SparseMatrix 1 1 Map.empty
    toSparse x = SparseMatrix 1 1 (Map.singleton (0,0) x)
    fromSparse (SparseMatrix 1 1 es) = Map.findWithDefault 0 (0,0) es
    fromSparse _ = error "Wrong matrix size"
    transpose = id
    add = (+)
    multiply = (*)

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

    transpose (SparseMatrix w h es) =
        SparseMatrix h w (Map.fromList [((j,i), x) | ((i,j), x) <- Map.toList es])
    
    minor row col (SparseMatrix w h es)
      | row < 0 || row >= h || col < 0 || col >= w = error "Minor index out of bounds"
      | otherwise = SparseMatrix (w-1) (h-1) (Map.fromList entries)
      where
        shift removed i = if i > removed then i-1 else i
        entries = [((shift row i, shift col j), x)
                  | ((i,j), x) <- Map.toList es, i /= row, j /= col]

    add (SparseMatrix wa ha a) (SparseMatrix wb hb b)
      | wa /= wb || ha /= hb = error "Incompatible matrix dimensions"
      | otherwise = SparseMatrix wa ha (Map.filter (/= 0) (Map.unionWith (+) a b))

    multiply (SparseMatrix wa ha a) (SparseMatrix wb hb b)
      | wa /= hb = error "Incompatible matrix dimensions"
      | otherwise = SparseMatrix wb ha (Map.filter (/= 0) products)
      where
        rightRows = Map.fromListWith (++) [(k, [(j,y)]) | ((k,j),y) <- Map.toList b]
        products = Map.fromListWith (+)
            [((i,j), x*y) | ((i,k),x) <- Map.toList a,
                            (j,y) <- Map.findWithDefault [] k rightRows]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = fromSparse (SparseMatrix w w (Map.fromList [((i,i), 1) | i <- [0..w-1]]))

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = fromSparse (SparseMatrix w h Map.empty)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix = multiply

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant matrix
  | w /= h = error "w!=h"
  | w == 0 = 1
  | Map.size es < w = 0
  | otherwise = sum [(-1)^j * x * determinant (minor 0 j m)
                    | ((0,j),x) <- Map.toList es, x /= 0]
  where
    m@(SparseMatrix w h es) = toSparse matrix
