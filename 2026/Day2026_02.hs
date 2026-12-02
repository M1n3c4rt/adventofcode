module Day2026_02 where

import Data.List (group, sortOn, transpose)
import Data.Ord (Down (Down))

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/02.txt"
    let parsed = map f $ head $ lines contents
    -- part 1
    print $ sum $ map smod $ sub parsed

    -- part 2
    print $ (\[as, bs] -> sum (map smod (sub as)) + sum bs) $ transpose $ map (\x -> [head x, 6 * (length x - 1)]) $ group $ sortOn Down parsed

smod :: Int -> Int
smod n = ((n - 1) `mod` 6) + 1

sub :: [Int] -> [Int]
sub x = zipWith (-) x (0 : x)

f :: Char -> Int
f 'o' = 1
f 'y' = 2
f 'g' = 3
f 'b' = 4
f 'v' = 5
f 'r' = 6