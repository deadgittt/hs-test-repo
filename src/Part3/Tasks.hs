module Part3.Tasks where

import Util (notImplementedYet)
import qualified Data.Map.Strict as Map
import Data.Foldable1 (foldl1')
import Data.IntMap (update)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)
-- ff f x :=
    -- x : ff f (f x) =:
    -- x : (f x) : ff f (f(f(x))) := ...

-- iterate' :: (a -> a) -> a -> [a]
-- iterate' f x = x : iterate' f (f x)



getDigits :: Int -> [Int]
getDigits a 
    | a >= 10   = a `mod` 10 : getDigits (a `div` 10)
    | a < 0     = getDigits (abs a)
    | a < 10    = [a]

counts0 :: Map.Map Int Int
counts0 = Map.empty

better :: (Int, Int) -> (Int, Int) -> (Int, Int)
better first second 
    | snd first >= snd second = first
    | otherwise               = second

bestPair :: [(Int, Int)] -> (Int, Int)
bestPair digitsCount = foldl1 better digitsCount 

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq intList = fst (bestPair (go (concatMap getDigits intList) counts0))
    where
        go [] counts     = Map.toList counts
        go (x:xs) counts = go xs (Map.insertWith (+) x 1 counts)  


takeElem :: (Eq a) => [a] -> a -> [a]
takeElem accumulated element 
    | element `elem` accumulated = accumulated
    | otherwise                  = element : accumulated

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq elements = foldl' takeElem [] elements


updateResult :: (Eq k) => k -> a -> [(k, [a])] -> [(k, [a])]
updateResult key val groups = go key val groups []
    where
        go key val [] newRes = (key, [val]) : newRes
        go key val (x:xs) newRes
            | fst x == key = newRes ++ ((fst x, val : snd x) : xs)
            | otherwise = go key val xs ((fst x, snd x) : newRes)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = go f l []
    where
        go _ []     res = res
        go f (x:xs) res = go f xs (updateResult (f x) x res)