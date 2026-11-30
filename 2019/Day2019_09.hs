module Day2019_09 where

import Intcode (getOutput, parse, runC)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2019/09.txt"
    -- part 1
    print $ head $ getOutput $ runC [1] $ parse contents
    -- part 2
    print $ head $ getOutput $ runC [2] $ parse contents
