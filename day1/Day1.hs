module Day1 (part1, part2) where

import Data.List (transpose, sortBy)
import qualified Data.Map as Map

parse :: String -> [Int]
-- parse = map (map read . words) . lines
parse s = map read $ lines s

-- sum of the product of each row
part1 :: String -> Int
part1 s = foldl (*) 1 (map (\(a,_) -> a) (take 3 (sortedList s)))

buildMap :: [Int] -> Map.Map Int Int-> Map.Map Int Int
buildMap [] m = m
buildMap (a : rest) m = buildMap rest (Map.insertWith (+) a 1 m)


sortUp :: (Ord a, Ord b) => (a,b) -> (a,b) -> Ordering  
sortUp (a1, b1) (a2, b2)
 | b1 < b2 = GT
 | b1 == b2 = EQ
 | otherwise = LT

sortDown :: (Ord a, Ord b) => (a,b) -> (a,b) -> Ordering  
sortDown (a1, b1) (a2, b2)
 | b1 > b2 = GT
 | b1 == b2 = EQ
 | otherwise = LT

sortedList :: String -> [(Int, Int)]
sortedList s = sortBy sortUp (Map.toList (buildMap (parse s) (Map.empty)))

sortedList2 :: String -> [(Int, Int)]
sortedList2 s = sortBy sortDown (Map.toList (buildMap (parse s) (Map.empty)))

part2 :: String -> Int
part2 s = foldl (*) 1 (map (\(a,_) -> a) (take 3 (sortedList2 s)))
