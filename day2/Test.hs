import Day2
import Control.Monad (unless)


check :: Bool -> IO ()
check ok = unless ok (error "check failed")

main :: IO ()
main = do
  inp_test <- readFile "day2/input.txt"
  check (part1 "roygbvroygbvroygbv" == 23)
  putStrLn ("part1 test: " ++ show (part1 inp_test))
  putStrLn ("part2 test: " ++ show (part2 inp_test))
  inp_real <- readFile "day2/input_real.txt"
  putStrLn ("part1: " ++ show (part1 inp_real))
  putStrLn ("part2: " ++ show (part2 inp_real))
