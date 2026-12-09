import Control.Monad (unless)
import Day8

check :: Bool -> IO ()
check ok = unless ok (error "check failed")

main :: IO ()
main = do
    inp_test <- readFile "day8/input.txt"
    putStrLn ("part1 test: " ++ show (part1 inp_test))
    putStrLn ("part2 test: " ++ show (part2 inp_test))

    inp_real <- readFile "day8/input_real.txt"
    putStrLn ("part1: " ++ show (part1 inp_real))
    putStrLn ("part2: " ++ show (part2 inp_real))
