module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f acc elems
    | []     <- elems = acc
    | (x:xs) <- elems = myFoldl f (f acc x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f acc elems
    | []     <- elems = acc
    | (x:xs) <- elems = f x (myFoldr f acc xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f elems = myFoldr step [] elems
    where
        step x accumulated = f x : accumulated 

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f elems = myFoldr step [] elems
    where
        step x accumulated = f x ++ accumulated 

-- myConcatMap f elems = myConcat (myMap f elems)

myConcat :: [[a]] -> [a]
myConcat elems = myFoldr step [] elems
    where
        step x accumulated = x ++ accumulated

myReverse :: [a] -> [a]
myReverse elems = myFoldl step [] elems
    where
        step accumulated x = x : accumulated 

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p elems = myFoldr step [] elems
    where
        step x accumulated
            | p x       = x : accumulated
            | otherwise = accumulated 

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p elems = myFoldr step ([], []) elems
    where
        step x (true, false)
            | p x       = (x : true, false)
            | otherwise = (true, x : false)

