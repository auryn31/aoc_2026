module Day6 (part1, part2, parseLine, buildMapFromString) where
import Data.List (find, dropWhileEnd, init, head, last, sortBy)
import Data.Char (isSpace)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Debug.Trace
import Numeric (showOct)


-- sum of the product of each row
part1 :: String -> Int
part1 s = getMiddleKey $ buildMapFromString s

part2 :: String -> Int
part2 s = 3

getMiddleKey :: Map.Map Int [Int] -> Int
getMiddleKey curr
  | length curr == 1 = head (Map.keys curr)
  | Map.null next = head (Map.keys curr) -- every key tied, no unique middle
  | otherwise = getMiddleKey next
  where next = dropSmallest curr

-- removes all keys that share the fewest neighbours and deletes them from the remaining neighbour lists
dropSmallest :: Map.Map Int [Int] -> Map.Map Int [Int]
dropSmallest curr = Map.map (filter (`Set.notMember` dropped)) (Map.withoutKeys curr dropped)
  where
    smallest = minimum (map length (Map.elems curr))
    dropped = Map.keysSet (Map.filter ((== smallest) . length) curr)

buildMapFromString s = buildMap . map parseLine $ lines s 

buildMap lines = foldl addLine Map.empty lines

addLine :: Map.Map Int [Int] -> (Int, [Int]) -> Map.Map Int [Int]
addLine curr (key, vals) = foldl addPair curr (concat [[(key, v), (v, key)] | v <- vals])

addPair curr (key, val) = case (Map.lookup key curr) of
  Just existing -> Map.insert key (existing ++ [val]) curr
  Nothing -> Map.insert key [val] curr 

parseLine :: String -> (Int, [Int])
parseLine s = (from, to) where
  [left, right] = splitOn '-' s
  from = read left
  to = map read (splitOn ',' right)


-- Helper
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])     -> [a]
  (a, _:rest) -> a : splitOn c rest
