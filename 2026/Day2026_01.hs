module Day2026_01 where

import Data.List (group, sort, sortOn)
import Data.Ord (Down (Down))

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/01.txt"
    let sol f = product $ map head $ take 3 $ sortOn (f . length) $ group $ sort $ map read $ lines contents
    -- part 1
    print $ sol Down

    -- part 2
    print $ sol id