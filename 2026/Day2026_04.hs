module Day2026_04 where

import Data.Maybe (isJust)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/04.txt"
    let sol s = head $ filter (\n -> isJust (scrunch n (intro s))) [1 ..]
    -- part 1
    print $ sum $ map sol $ lines contents
    -- part 2
    print $ sol $ filter (/= '\n') contents

intro :: String -> [Maybe Char]
intro = map helper
  where
    helper '?' = Nothing
    helper c = Just c

scrunch :: Int -> [Maybe Char] -> Maybe [Maybe Char]
scrunch n cs = let (xs, ys) = splitAt n cs in if null (drop n ys) then z xs ys else z xs ys >>= scrunch n
  where
    z (Nothing : as) (Nothing : bs) = (Nothing :) <$> z as bs
    z (Just a : as) (Nothing : bs) = (Just a :) <$> z as bs
    z (Nothing : as) (Just b : bs) = (Just b :) <$> z as bs
    z (Just a : as) (Just b : bs) = if a == b then (Just a :) <$> z as bs else Nothing
    z [] bs = Just bs
    z as [] = Just as