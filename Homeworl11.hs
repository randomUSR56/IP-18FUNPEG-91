module Homework11 where

insertWithPredicate :: (a -> a -> Bool) -> a -> [a] -> [a]
insertWithPredicate _ x [] = [x]
insertWithPredicate p x (y:ys)
  | p x y     = x : y : ys
  | otherwise = y : insertWithPredicate p x ys

filterMulti :: [(a -> Bool)] -> [a] -> [a]
filterMulti ps = filter (\x -> all ($ x) ps)

reverseApply :: (Int -> Int) -> Int -> Int
reverseApply f n = head [x | x <- [0..], f x == n]

generateList :: (Integer -> a) -> [a]
generateList f = map f [0..]

