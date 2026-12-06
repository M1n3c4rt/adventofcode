module Day2026_05 where

import Data.Char (intToDigit)
import Data.List.Extra (nubSort)
import Utility.AOC (extrapolate, numbers')

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/05.txt"
    let sol = iterate (press (map parse $ words contents)) [0]
    -- part 1
    print $ sum $ sol !! 3
    -- part 2
    print $ sum $ extrapolate (maxBound :: Int) sol

toOctal 0 = "0"
toOctal n = let (q, r) = n `divMod` 8 in intToDigit r : toOctal q

parse :: String -> (Int -> Int)
parse (_ : cs)
    | '-' `elem` cs = let [a, b] = numbers' cs in read . map (\c -> if c == intToDigit a then intToDigit b else c) . show
    | otherwise = case cs of
        "oct]" -> read . reverse . toOctal
        "bksp]" -> read . (\c -> if null c then "0" else c) . init . show
        ('*' : n) -> (* read (init n))
        ('/' : n) -> (`div` read (init n))
        n -> read . (++ init n) . show

press :: [Int -> Int] -> [Int] -> [Int]
press fns cs = nubSort $ do
    f <- fns
    c <- cs
    return $ if f c >= 10000 then c else f c