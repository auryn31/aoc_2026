module Day4 (part1, part2, eq, calcMinMatch, updatePattern) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, find)
import qualified Data.Map as Map
import Debug.Trace

-- sum of the product of each row
part1 :: String -> Int
part1 s = foldl (+) 0 (map calcMinMatch $ lines s)

part2 :: String -> Int
part2 s = calcMinMatch (foldl (++) "" $ lines s)

-- extend :: [String] -> [Char] -> [String]
-- extend ss cs = [s ++ [c] | s <- ss, c <- cs]

calcMinMatch s = findMinMatch (take 1 s) s

findMinMatch pattern target = retPat
  where
    retPat = if match pattern target then length pattern else findMinMatch (pattern ++ [(target !! length pattern)]) target

match :: String -> String -> Bool
match _ "" = True
match pattern target = ret
  where
    slice = take (length pattern) target
    ret =
        if eq slice pattern
            then
                match (updatePattern pattern target) (drop (length pattern) target)
            else
                False

-- Helper
eq :: String -> String -> Bool
eq [] _ = True
eq (a : as) (b : bs)
    | a == '?' = eq as bs
    | b == '?' = eq as bs
    | a == b = eq as bs
    | otherwise = False

replaceAt :: String -> (Int, Char) -> String
replaceAt s (idx, val) =
    if valAt /= '?'
        then s
        else take idx s ++ [val] ++ drop (idx + 1) s
  where
    valAt = s !! idx

updatePattern :: String -> String -> String
updatePattern pattern target = patNew
  where
    numList = zip [0 ..] target
    modList = map (\(a, b) -> (a `mod` (length pattern), b)) numList
    patNew = foldl replaceAt pattern modList
