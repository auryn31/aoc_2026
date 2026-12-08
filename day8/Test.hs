import Control.Monad (unless)
import Day8

check :: Bool -> IO ()
check ok = unless ok (error "check failed")

main :: IO ()
main = do
    inp_test <- readFile "day8/input.txt"
    putStrLn ("part1 test: " ++ show (part1 inp_test))
    -- putStrLn ("part1 test: " ++ show (parseInput inp_test))

    -- putStrLn ("expected 3: " ++ show (calcMinMatch "rgbrgbrgbr"))
    -- putStrLn ("expected aa: " ++ show (updatePattern "a?" "aa"))
    -- putStrLn ("part2 test: " ++ show (part2 inp_test))
    inp_real <- readFile "day8/input_real.txt"

    -- check (part1 inp_real == 7960)
    putStrLn ("part1: " ++ show (part1 inp_real))

-- putStrLn ("part2: " ++ show (part2 inp_real))

-- putStrLn ("part1: 7960")

-- check (part2 inp_real == 1681)
-- putStrLn ("part1: 1681")
