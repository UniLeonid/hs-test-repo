module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : finc f (n + 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)


digitsCount :: Int -> [(Int, Int)] -> [(Int, Int)]
digitsCount n counted
  | n < 0     = digitsCount (-n) counted
  | n < 10    = append n counted
  | otherwise = digitsCount (n `div` 10) (append (n `mod` 10) counted)
  where
    append :: Int -> [(Int, Int)] -> [(Int, Int)]
    append n' [] = [(n', 1)] 
    append n' ((d, x):xs)
      | d == n'   = [(d, x + 1)] ++ xs
      | otherwise = [(d, x)] ++ append n' xs

digitsCountAll :: [Int] -> [(Int, Int)] -> [(Int, Int)]
digitsCountAll [] counted = counted
digitsCountAll (x:xs) counted = digitsCountAll xs (digitsCount x counted)

maxBy :: (a -> Int) -> [a] -> a
maxBy f (a:as) = fst (maxBy' as (a, f a))
  where
    maxBy' [] acc = acc
    maxBy' (x:xs) acc@(_, maxValue)
      | value > maxValue = maxBy' xs (x, value) 
      | otherwise        = maxBy' xs acc
      where
        value = f x

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq [] = -1
mostFreq numbers = fst (maxBy snd (digitsCountAll numbers []))

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (x:xs) = [x] ++ uniq (filter (/= x) xs)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = map (\k -> (k, filter (\x -> f x == k) l)) (uniq (map f l))
