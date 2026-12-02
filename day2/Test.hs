import Day2

main :: IO ()
main = do
  inp_test <- readFile "day2/input.txt"
  putStrLn ("part1 test: " ++ show (part1 inp_test))
  putStrLn ("part2 test: " ++ show (part2 inp_test))
  inp_real <- readFile "day2/input_real.txt"
  putStrLn ("part1: " ++ show (part1 inp_real))
  putStrLn ("part2: " ++ show (part2 inp_real))
