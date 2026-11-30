module Gyak11 where
import Data.List (foldl', group)

myZipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
myZipWith f (x:xs) (y:ys) = x `f` y : myZipWith f xs ys
myZipWith _ _ _ = []

myGroup :: Eq a => [a]{-véges-} -> [[a]]
myGroup [] = []
myGroup ys@(x:xs) = a : myGroup b where
    (a,b) = span (==x) ys

count :: (a -> Bool) -> [a] -> Int
count p = acc 0 where
    acc n [] = n
    acc n (x:xs)
        | p x = acc (n + 1) xs
        | otherwise = acc n xs

count' p = foldl' (\n x -> if p x then n + 1 else n) 0

myAll :: (a -> Bool) -> [a]{-véges-} -> Bool
myAll _ [] = True
myAll p (x:xs) = p x && myAll p xs

filters :: Eq a => [a] -> [a] -> [a]
-- filters xs ys = filter (\y -> notElem y xs) ys
filters xs ys = filter (`notElem` xs) ys

applyOnNeighbours :: (a -> a -> a) -> [a] -> [a]
applyOnNeighbours f [] = []
applyOnNeighbours f (x:xs) = zipWith f (x:xs) xs

--pascalTriangle :: [[Integer]]
--pascalTriangle = pasc [1] where
--    pasc (x:xs) = (x:xs) : pasc (?)

compress :: Eq a => [a] -> [(a, Int)]
compress [] = []
compress (x:xs) = (x, n) : compress rest where
    (n, rest) = acc 1 xs
    acc k (y:ys)
        | y == x = acc (k + 1) ys
    acc k ys = (k, ys)

compress' :: Eq a => [a] -> [(a, Int)]
compress' = map (\g@(x:_) -> (x, length g)) . group
