module Day2026_02 where

import Data.List (delete)
import Data.List.Extra (maximumOn)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/02.txt"
    -- part 1
    print $ sum $ run [] road $ head $ lines contents

    -- part 2
    print $ sum $ maxRun [] road $ head $ lines contents

road = cycle "roygbv"

run acc (r : rs) (c : prog) = let (a, b) = span (/= c) rs in run (length (r : a) : acc) b prog
run acc r [] = acc

oneRun (r : rs) c = let (a, _) = span (/= c) rs in length (r : a)

maxRun acc r [] = acc
maxRun acc (r : rs) prog =
    let c = maximumOn (oneRun (r : rs)) prog
        (a, b) = span (/= c) rs
     in maxRun (length (r : a) : acc) b (delete c prog)