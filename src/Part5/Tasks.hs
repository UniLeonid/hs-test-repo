module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f b [] = b
myFoldl f b (a:as) = myFoldl f (f b a) as

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f b [] = b
myFoldr f b (a:as) = f a (myFoldr f b as)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f as = myFoldr (\a b -> [f a] ++ b) [] as

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f as = myFoldr (\a b -> f a ++ b) [] as

myConcat :: [[a]] -> [a]
myConcat as = myFoldr (\a b -> a ++ b) [] as

myReverse :: [a] -> [a]
myReverse as = myFoldl (\b a -> [a] ++ b) [] as

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p as = myFoldr (\a b -> if p a then [a] ++ b else b) [] as

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p as = myFoldr (\a ~(bt, bf) -> if p a then ([a] ++ bt, bf) else (bt, [a] ++ bf)) ([], []) as

