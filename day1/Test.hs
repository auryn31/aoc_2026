import Day1

main :: IO ()
main = do
  inp_test <- readFile "day1/input.txt"
  putStrLn ("part1 test: " ++ show (part1 inp_test))
  putStrLn ("part2 test: " ++ show (part2 inp_test))
  inp_real <- readFile "day1/input_real.txt"
  putStrLn ("part1: " ++ show (part1 inp_real))
  putStrLn ("part2: " ++ show (part2 inp_real))
