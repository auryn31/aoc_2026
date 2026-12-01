import DayN
import System.Directory (doesFileExist)

-- (input, expected) pairs from the puzzle examples
example1, example2 :: [(String, Int)]
example1 = [("", 0)]
example2 = [("", 0)]

check :: String -> (String -> Int) -> [(String, Int)] -> IO ()
check name f cases = mapM_ one (zip [1 :: Int ..] cases)
  where
    one (i, (inp, want))
      | f inp == want = putStrLn ("ok   " ++ name ++ " #" ++ show i)
      | otherwise = putStrLn ("FAIL " ++ name ++ " #" ++ show i ++ ": got " ++ show (f inp) ++ ", want " ++ show want)

main :: IO ()
main = do
  check "part1" part1 example1
  check "part2" part2 example2
  ok <- doesFileExist "dayN/input.txt"
  if ok
    then do
      inp <- readFile "dayN/input.txt"
      putStrLn ("part1: " ++ show (part1 inp))
      putStrLn ("part2: " ++ show (part2 inp))
    else putStrLn "no dayN/input.txt, skipping real run"
