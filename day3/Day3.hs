module Day3 (part1, part2) where
import Data.List (find, dropWhileEnd)
import Data.Char (isSpace)
import qualified Data.Map as Map
import Debug.Trace


-- sum of the product of each row
part1 :: String -> Int
part1 s = calcSqares dim pos dim matrix 0 where
  -- (dim, matrix ) = trace (show $ parse s) parse s
  (dim, matrix ) = parse s
  pos = dim * dim

part2 :: String -> Int
part2 s = 3

parse :: String -> (Int, Map.Map Int Char)
parse s = (dimesion, indexedLines)  where
  allLines = map strip $ lines s
  dimesion = length allLines
  indexedLines = buildMap $ flatten allLines

calcSqarePos :: Int -> Int -> Int -> [Int]
calcSqarePos dim base pos = res where
  s = base - 1
  res = [pos, pos + s, dim * s + pos, s * dim + pos + s ]
  -- pos = [base, base + (2 * dimension)  , base + (dimension * dimension) - dimension, base + (dimension * dimension) - 1 ]
  -- r = trace (show res) res 


isSquare dimension base pos matrix 
  | pos `mod` dimension + base - 1 >= dimension = 0
  | all (\a -> isTree a matrix) $ calcSqarePos dimension base pos = 1 
  | otherwise = 0

isTree pos matrix = case Map.lookup pos matrix of
  Nothing -> False
  Just val -> val == '#'

calcSqares :: Int -> Int -> Int -> Map.Map Int Char -> Int -> Int
calcSqares 1 _ _ _ squares = squares
-- calcSqares dimension 0 matrix squares = calcSqares (dimension - 1) (Map.size matrix) matrix squares
calcSqares dimension position initDimension matrix squares
  | position >= 0 = if isTree position matrix then calcSqares dimension (position - 1) initDimension matrix (squares + (isSquare initDimension dimension position matrix)) else 
  calcSqares dimension (position - 1) initDimension matrix squares
  | otherwise = calcSqares (dimension - 1) (initDimension * initDimension) initDimension matrix squares
-- calcSqares dimension position matrix squares = calcSqares newSqares dim pos matrix where
  -- clalc if match ->
  
  

-- Helper
flatten :: [[a]] -> [a]         
flatten xs = (\z n -> foldr (\x y -> foldr z y x) n xs) (:) []

strip :: String -> String
strip = dropWhileEnd isSpace . dropWhile isSpace

buildMap :: [Char] -> Map.Map Int Char
-- buildMap [] m = m
-- buildMap (a : rest) m = buildMap rest $ Map.insertWith (+) a 1 m
--Map.filter (\a -> a == '#') $ 
buildMap s = Map.filter (\a -> a == '#') $ Map.fromList $ zip [0..] s
