module Gyak10 where

addInt :: Integer -> Integer -> Integer
addInt x y = x + y

evenPairs :: (Integral a) => [(a,a)] -> [(a,a)]
evenPairs xs = filter (\(x, y) -> even (x + y)) xs -- lambdaexpression \ . -> .

myMap :: (a -> b) -> [a] -> [b]
myMap _ []     = []
myMap f (x:xs) = f x : myMap f xs

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter p (x:xs)
    | p x = x : myFilter p xs
    | otherwise = myFilter p xs

myTakeWhile :: (a -> Bool) -> [a] -> [a]
myTakeWhile _ [] = []
myTakeWhile f (x:xs)
    | f x = x : (myTakeWhile f xs)
    | otherwise = []

myDropWhile :: (a -> Bool) -> [a] -> [a]
myDropWhile _ [] = []
myDropWhile f (x:xs)
    | f x = myDropWhile f xs
    | otherwise = x : xs

myIterate :: (a -> a) -> a -> [a]
myIterate f e = e : myIterate f (f e)

fibPairs :: [(Integer, Integer)]
fibPairs = myIterate (\(a, b) -> (b, a + b)) (0, 1)

myAny :: (a -> Bool) -> [a] {- véges -} -> Bool
myAny _ [] = False
myAny p (x:xs) = p x || myAny p xs

myElem :: Eq a => a -> [a] {- véges -} -> Bool
myElem e xs = any (==e) xs
