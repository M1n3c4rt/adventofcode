module Day2026_11 where

import Data.List.Extra (sortOn)
import Data.Maybe (catMaybes)
import Utility.AOC (rangeIntersect)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/11.txt"
    -- part 1
    print $ foldl (\acc f -> f acc) 2026 $ map parse $ lines contents

    -- part 2
    print $ sum $ map (\(a, b) -> b - a + 1) $ foldr (\c acc -> rangeUnions $ sortOn fst $ concatMap (parseRange c) acc) [(2026, 2026)] $ lines contents

parse :: String -> (Int -> Int)
parse s = case words s of
    [_, _, _, "+", n] -> (+ read n)
    [_, _, n, "-", _] -> (read n -)
    [_, _, _, "+", n, _, _, dir, k] -> (\m -> if (m > read k) == (dir == ">") then m + read n else m)
    [_, _, n, "-", _, _, _, dir, k] -> (\m -> if (m > read k) == (dir == ">") then read n - m else m)

parseRange :: String -> (Int, Int) -> [(Int, Int)]
parseRange s (ra, rb) = case words s of
    [_, _, _, "+", n'] -> let n = read n' in [(ra - n, rb - n)]
    [_, _, n', "-", _] -> let n = read n' in [(n - rb, n - ra)]
    [_, _, m', op, n', _, _, dir, k'] ->
        let k = read k'; n = read n'; m = read m'
         in catMaybes
                [ rangeIntersect (if dir == ">" then (minBound, k) else (k, maxBound)) (ra, rb)
                , rangeIntersect (if dir == ">" then (k + 1, maxBound) else (minBound, k - 1)) $
                    if op == "+" then (ra - n, rb - n) else (m - rb, m - ra)
                ]

rangeUnion (a, b) (c, d) = if c > b + 1 || a > d + 1 then Nothing else Just (min a c, max b d)

rangeUnions (a : b : rs) = case rangeUnion a b of
    Nothing -> a : rangeUnions (b : rs)
    Just c -> rangeUnions (c : rs)
rangeUnions rs = rs