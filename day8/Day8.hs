module Day8 (part1, part2, parseInput, charAt) where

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

-- part 2 doesn't build the string: it traces each letter back to the seed (see word-pass.html)
part2 :: String -> String
part2 s = password seed (start + 100000000000000) len
  where
    (seed, start, len) = parseInput s

password :: String -> Int -> Int -> String
password seed start n = [charAt seed (start - 1 + j) | j <- [0 .. n - 1]]

-- letter at 0-based index i. length after round n = m + n(n+1)/2.
-- round n wrote index i as its k-th letter, copied (reversed) from index 2n - 2 - k.
charAt :: String -> Int -> Char
charAt seed i
    | i < m = seed !! i
    | otherwise = charAt seed (2 * n - 2 - (i - len (n - 1)))
  where
    m = length seed
    len k = m + k * (k + 1) `div` 2
    guess = floor (sqrt (2 * fromIntegral i :: Double))
    n = until (\k -> len k > i) (+ 1) (max 1 (guess - m - 2))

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
