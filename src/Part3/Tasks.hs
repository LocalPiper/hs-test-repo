module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq l = 
    let digits n = if n == 0 then [] else (n `mod` 10) : digits (n `div` 10)
        l' = concat (map digits l)
    in fst (foldl (\p1 p2 -> if snd p1 < snd p2 then p2 else p1) (0, 0) [(i, length (filter (==i) l')) | i <- [0..9]])

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq = foldl (\seen x -> if x `elem` seen then seen else x : seen) []

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = 
    let tryAdd x pl = case pl of
                        [] -> [(f x, [x])]
                        h : t -> if f x == fst h then (fst h, x : snd h) : t else h : tryAdd x t
    in foldl (\acc x -> tryAdd x acc) [] l
