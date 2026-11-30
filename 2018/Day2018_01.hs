module Day2018_01 where

import Data.List (delete)
import qualified Data.Set as S

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2018/01.txt"
    -- part 1
    print $ sum $ map (read . delete '+') $ lines contents
    -- part 2
    print $ duplicate S.empty $ scanl (+) 0 $ cycle $ map (read . delete '+') $ lines contents

duplicate finished (x : xs)
    | x `S.member` finished = x
    | otherwise = duplicate (S.insert x finished) xs
