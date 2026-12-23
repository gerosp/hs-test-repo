module Part3.Tasks where
    
import Util (notImplementedYet)
-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x= [x] ++ map f (ff f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq xs = snd (maximum [(mostFreqCount digits d, d) | d <- [0..9]])
  where digits = concatMap splitDigits xs

splitDigits :: Int -> [Int]
splitDigits n
  | q == 0 = [abs r]
  | otherwise = abs r : splitDigits q
  where (q,r) = n `quotRem` 10

mostFreqCount :: [Int] -> Int -> Int
mostFreqCount digits d = length (filter (== d) digits)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq []     = []
uniq (x:xs) = x : uniq (filter (/= x) xs)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f = foldl add []
  where
    add [] x = [(f x, [x])]
    add ((k, xs) : arr) x
      | f x == k  = (k, xs ++ [x]) : arr
      | otherwise = (k, xs) : add arr x