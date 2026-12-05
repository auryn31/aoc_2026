module Day5 (part1, part2) where
import Data.List (find, dropWhileEnd, init, head, last, sortBy)
import Data.Char (isSpace)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Debug.Trace
import Numeric (showOct)


-- sum of the product of each row
part1 :: String -> Int
part1 s = calcTimes3 (actionList s)

part2 :: String -> Int
part2 s = sum . Map.keys $ addCombinations (actionList s) (Map.singleton 0 []) True

sortAc (a1, b1) (a2, b2)
  | a1 < a2 = LT
  | a1 > a2 = GT
  | a1 == a2 = EQ

calcTimes3 :: [Action] -> Int
calcTimes3 l = sum . Set.toList . Set.fromList $ map applyList allLi where
  allLi = [[]] ++ [[x] | x <- l] ++ [[x, y] | x <- l, y <- l] ++ [[x, y, z] | x <- l, y <- l, z <- l]


-- Expands the map of reachable value -> button sequence by one press per round,
-- keeping the first (shortest) sequence found. The Bool says whether the last round added anything.
addCombinations :: [Action] -> Map.Map Int [Action] -> Bool -> Map.Map Int [Action]
addCombinations _ curr False = curr
addCombinations acts curr True = addCombinations acts added changed where
  new = Map.fromList [(apply v a, ps ++ [a]) | (v, ps) <- Map.toList curr, a <- acts]
  -- drop all keys that are bigger than 9999
  added = Map.union curr (Map.filterWithKey (\k _ -> k <= 9999) new)
  changed = Map.size added /= Map.size curr




-- foldl (+) 0 (trace (show [applyList [x,y,z] | x <- l, y <-l, z <- l]) [applyList [x,y,z] | x <- l, y <-l, z <- l])

applyList actions = foldl apply 0 actions

actionList :: String -> [Action]
actionList l = map parseAction . map removeBrackets $ splitButtons l

splitButtons :: String -> [String]
splitButtons s = words s

removeBrackets :: String -> String
removeBrackets s = drop 1 $ init s


data Action =
  Append Int | Multiply Int | Divide Int | Replace Char Char | Oct | Backspace
  deriving (Show)

isNum (Append s) = True
isNum _ = False

parseAction :: String -> Action
parseAction act 
  | length act == 1 = Append (read act)
  | act == "oct" = Oct
  | act == "bksp" = Backspace
  | (head act) == '/' = Divide (read (drop 1 act))
  | (head act) == '*' = Multiply (read (drop 1 act))
  | otherwise = Replace (head act) (last act)


apply :: Int -> Action -> Int
apply s (Append num) 
  | s == 0 = num
  | otherwise = s * 10 + num
apply s (Divide num) 
  | s == 0 = 0
  | otherwise = div s num
apply s (Multiply num)  = s * num
apply s Backspace = div s 10
apply s Oct = read (showOct s "")
apply s (Replace a b) = replaceDigitStr a b s


replaceDigitStr :: Char -> Char -> Int -> Int
replaceDigitStr old new n = read (map swapChar (show n))
  where
    swapChar c
      | c == old  = new
      | otherwise = c

