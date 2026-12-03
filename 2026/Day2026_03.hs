module Day2026_03 where

import qualified Data.Set as S
import Utility.AOC (choose, enumerateFilter, permute)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/03.txt"
    let l = enumerateFilter (== '#') contents
    let s = S.fromList l
    let sol = filter (\[a, b] -> all (`S.member` s) (genSquare a b)) $ choose 2 l
    -- part 1
    print $ (`div` 2) $ length $ filter (\[a, b] -> inLine a b) sol

    -- part 2
    print $ (`div` 2) $ length sol

genSquare :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
genSquare (x1, y1) (x2, y2) = [(x2 + dy, y2 - dx), (x2 + dy - dx, y2 - dx - dy)]
  where
    (dx, dy) = (x2 - x1, y2 - y1)

inLine :: (Int, Int) -> (Int, Int) -> Bool
inLine (x1, y1) (x2, y2) = x2 - x1 == 0 || y2 - y1 == 0