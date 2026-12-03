module Day2026_03 where

import qualified Data.Set as S
import Utility.AOC (enumerateFilter, permute)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/03.txt"
    let l = enumerateFilter (== '#') contents
    let s = S.fromList l
    let sol f = print $ (`div` 4) $ length $ filter f $ permute 2 $ enumerateFilter (== '#') contents
    -- part 1
    sol (\[a, b] -> inLine a b && all (`S.member` s) (genSquare a b))

    -- part 2
    sol (\[a, b] -> all (`S.member` s) $ genSquare a b)

genSquare (x1, y1) (x2, y2) = [(x1, y1), (x2, y2), (x2 + dy, y2 - dx), (x2 + dy - dx, y2 - dx - dy)]
  where
    (dx, dy) = (x2 - x1, y2 - y1)

inLine (x1, y1) (x2, y2) = dx * dy == 0
  where
    (dx, dy) = (x2 - x1, y2 - y1)