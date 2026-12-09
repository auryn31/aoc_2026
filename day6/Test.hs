import Day6
import Control.Monad (unless)


check :: Bool -> IO ()
check ok = unless ok (error "check failed")

main :: IO ()
main = do
  inp_test <- readFile "day6/input.txt"
  putStrLn ("part1 test: " ++ show (part1 inp_test))
  putStrLn ("parseLine " ++ show (parseLine "5-7,6,2"))
  putStrLn ("buildMapFromString  " ++ show (buildMapFromString inp_test))

  -- putStrLn ("part2 test: " ++ show (part2 inp_test))
  inp_real <- readFile "day6/input_real.txt"
  -- -- check (part1 inp_real == 366)
  putStrLn ("part1: " ++ show (part1 inp_real))
  -- putStrLn ("part2: " ++ show (part2 inp_real))

