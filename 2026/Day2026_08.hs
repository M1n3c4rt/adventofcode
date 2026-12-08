module Day2026_08 where

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/08.txt"
    let (a, b, c) = parse contents
        sol start = putStrLn $ map ((a !!) . subtract 1 . (`lower` length a)) [b + start .. b + start + c - 1]
    -- part 1
    sol 0
    -- part 2
    sol 100000000000000

parse :: String -> (String, Int, Int)
parse ls = let [_, a, _, _, b, _, _, c] = words ls in (a, read b, read c)

bracket, invbracket :: Int -> Int
bracket n = floor $ (* 0.5) $ -1 + sqrt (fromIntegral $ 1 + 8 * n)
invbracket k = k * (k + 1) `div` 2

lower :: Int -> Int -> Int
lower n seedl = if l <= seedl then l else lower l seedl
  where
    k = bracket (n - seedl - 1)
    n' = invbracket k + seedl + 1
    l = 2 * k + 1 - (n - n')