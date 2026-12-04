module Day2026_04 where

import Data.List.Extra (nub, transpose)
import Data.Maybe (catMaybes, mapMaybe)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/04.txt"
    let sol s = length $ head $ mapMaybe (`scrunch` (intro s)) [1 ..]
    -- part 1
    print $ sum $ map sol $ lines contents
    -- part 2
    print $ sol $ filter (/= '\n') contents

scrunch :: Int -> [Maybe Char] -> Maybe String
scrunch n cs = mapM (helper . nub . catMaybes) $ transpose $ chunksOf n cs
  where
    helper [] = Just 'r'
    helper [x] = Just x
    helper _ = Nothing

intro :: String -> [Maybe Char]
intro = map helper
  where
    helper '?' = Nothing
    helper c = Just c

chunksOf :: Int -> [Maybe Char] -> [[Maybe Char]]
chunksOf n cs = case splitAt n cs of
    (xs, []) -> [xs ++ replicate (n - length xs) Nothing]
    (xs, ys) -> xs : chunksOf n ys