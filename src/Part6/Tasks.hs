{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map (Map, fromList, findWithDefault)
import Test.Tasty.QuickCheck (idempotentIOProperty)
import GHC.Float (ceilingFloat)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    matrixWidth  :: mx -> Int
    matrixHeight :: mx -> Int
    matrixAt     :: mx -> Int -> Int -> Int
    generateMatrix :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    matrixWidth  _ = 1
    matrixHeight _ = 1
    matrixAt val x y
        | x == 0 && y == 0 = val
        | otherwise = error "matrixAt: индекс вышел за границу"
    
    generateMatrix width height cell
        | width == 1 && height == 1 = cell 0 0
        | otherwise = error "generateMatrix: для Int матрица может быть только 1 на 1"

instance Matrix [[Int]] where
    matrixHeight rows = length rows
    
    matrixWidth rows
        | []             <- rows = 0
        | (firstRow : _) <- rows = length firstRow

    matrixAt rows i k = (rows !! i) !! k

    generateMatrix width height cell = 
                            [
                                [cell i k | k <- [0..width-1]]
                                | i <- [0..height-1]
                            ]

instance Matrix (SparseMatrix Int) where
    matrixWidth  matrix = sparseMatrixWidth matrix
    matrixHeight matrix = sparseMatrixHeight matrix


    matrixAt matrix i k = findWithDefault 0 (i, k) (sparseMatrixElements matrix)
    
    generateMatrix width height cell =
        SparseMatrix width height
        (fromList
            [
                ((i, k), value)
                | i <- [0..height-1], k <- [0..width-1],
                let value = cell i k, value /= 0
                
            ]
        )

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = generateMatrix w w idMatrix
    where
        idMatrix i k
            | i == k    = 1
            | otherwise = 0 

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = generateMatrix w h (\_ _ -> 0)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix m1 m2
    | matrixWidth m1 /= matrixHeight m2 = error "multiplyMatrix: размерности матриц несогласованны"
    | otherwise = generateMatrix (matrixWidth m2) (matrixHeight m1) cell
        where
            cell i k = 
                foldl' (+) 0 
                            [
                            (matrixAt m1 i t) * (matrixAt m2 t k)
                            | t <- [0..matrixWidth m1 - 1]
                            ]

minorMatrix :: Matrix m => m -> Int -> m
minorMatrix m colNum = generateMatrix (matrixWidth m - 1) (matrixHeight m - 1) cell
    where
        cell i k
            | k < colNum = matrixAt m (i+1) (k)
            | otherwise  = matrixAt m (i+1) (k+1)

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant matrix
    | matrixWidth matrix /= matrixHeight matrix = error "determinant: матрица должна быть квадратной"
    | matrixWidth matrix == 0                   = 1
    | matrixWidth matrix == 1                   = matrixAt matrix 0 0
    | otherwise = 
        sum [
            (-1)^k * (matrixAt matrix 0 k) * (determinant (minorMatrix matrix k))
            | k <- [0..matrixHeight matrix - 1]
            ]

