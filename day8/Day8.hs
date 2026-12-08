module Day8 (part1, part2, parseInput) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, find)
import qualified Data.Map as Map
import Debug.Trace

-- sum of the product of each row
part1 :: String -> String
part1 s = take len $ drop (start - 1) str
  where
    (seed, start, len) = parseInput s
    -- str = trace (show $ extendToSize (start + len) 1 seed) (extendToSize (start + len) 1 seed)
    str = extendToSize (start + len) 1 seed

part2 :: String -> String
part2 s = take len $ drop (start - 1) str
  where
    (seed, startIn, len) = parseInput s
    start = startIn + 100000000000000
    -- str = trace (show $ extendToSize (start + len) 1 seed) (extendToSize (start + len) 1 seed)
    str = extendToSize (start + len) 1 seed

extendToSize size currIdx currStr
    | length currStr >= size = currStr
    | otherwise = extendToSize size (currIdx + 1) (extendString (currIdx, currStr))

extendString (idx, curr) = curr ++ (reverse $ take idx $ drop (idx - 1) curr)

parseInput :: String -> (String, Int, Int)
parseInput s = (seed, pwStart, pwLength)
  where
    [seedS, pwS, pwL] = lines s
    seed = parseSeed seedS
    pwStart = parseStart pwS
    pwLength = parseLength pwL

parseSeed s = drop 6 s
parseStart s = read $ drop 16 s
parseLength s = read $ drop 17 s
