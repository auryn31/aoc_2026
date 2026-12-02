module Day2 (part1, part2) where
import Data.List (find)
import Data.Char (isSpace)
import qualified Data.Map as Map
import Debug.Trace

pattern = ['r', 'o', 'y', 'g', 'b', 'v','r', 'o', 'y', 'g', 'b', 'v']

-- sum of the product of each row
part1 :: String -> Int
part1 s = calcPart1 (parse s) 'r' 0


calcPart1::[Char] -> Char -> Int -> Int
calcPart1 [] currentPos currentSum = currentSum
calcPart1 (x:xs) currentPos currentSum = calcPart1 xs x ((+) currentSum (calcSteps currentPos x))


split:: [Char] -> String -> [Char]
split curr [] = curr
split curr (x:xs) = (++) [x] $  split curr xs

rstrip = reverse . dropWhile isSpace . reverse

parse :: String -> [Char]
parse s = rstrip s

calcSteps:: Char -> Char -> Int
calcSteps a b = case (firstOccurrance a) of
  Nothing -> 0
  Just (posA, _) -> case (afterOccurrance b posA) of
    Nothing -> 0
    Just (posB, _) -> (-) posB  posA

firstOccurrance :: Char -> Maybe (Int, Char)
firstOccurrance s = find (\(_, v) -> v==s) (zip [0..] pattern)

afterOccurrance :: Char -> Int -> Maybe (Int, Char)
afterOccurrance s n = find (\(_, v) -> v==s) (drop ((+) 1 n) (zip [0..] pattern))

getNext :: Char -> Int -> Char
getNext pos idx = case (firstOccurrance pos) of
  Nothing -> 'x'
  Just (posA, _) -> pattern!!((+) posA idx)


reorder :: [Char] -> Char -> Map.Map Char Int -> Int -> [Char]
reorder order currPos currMap currIdx = if Map.size currMap  == 0
  then order
  else
    let nextPos = (getNext currPos currIdx) in
    case (Map.lookup nextPos currMap) of
      Nothing -> reorder order currPos currMap ((-) currIdx 1)
      Just  num
        | num > 0 -> reorder ((++) [currPos] order) nextPos (Map.insert nextPos ((-) num 1) currMap) 6
        | otherwise -> reorder order currPos (Map.delete nextPos currMap) ((-) currIdx 1)

part2 :: String -> Int
-- part2 s = trace (show $ buildMap (parse s) Map.empty) (5)
part2 s = calcPart1 ordered 'r' 0
  where
    counts  = buildMap (parse s) Map.empty
    ordered = reverse (reorder [] 'r' counts 6)

buildMap :: [Char] -> Map.Map Char Int-> Map.Map Char Int
buildMap [] m = m
buildMap (a : rest) m = buildMap rest $ Map.insertWith (+) a 1 m
