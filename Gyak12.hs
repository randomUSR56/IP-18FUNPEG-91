module Gyak12 where
import Data.Char (isSpace)
import Prelude
import Data.List (group, sort)

notNull :: [a] -> Bool
notNull = not . null

myEven :: Integral a => a -> Bool
myEven = (==0) . (`mod` 2)

numbersMadeOfOnes :: [Integer]
-- numbersMadeOfOnes = iterate (\x -> (x*10)+1) 1
numbersMadeOfOnes = iterate ((+1) . (*10)) 1

dropSpaces :: String -> String
dropSpaces = dropWhile isSpace

trim :: String -> String
trim = reverse . dropSpaces . reverse . dropSpaces

firstLetters :: String -> String
firstLetters = unwords . (map (take 1)) . words

monogram :: String -> String
monogram = unwords . (map (++ ".")) . (map (take 1)) . words

myUntil :: (a -> Bool) -> (a -> a) -> a -> a
myUntil p f = head . (filter p) . (iterate f)

uniq :: Ord a => [a] -> [a]
uniq = map head . group . sort