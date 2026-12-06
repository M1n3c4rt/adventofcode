module Day2026_06 where

import qualified Data.HashMap.Strict as HM
import Data.List (genericLength, sortOn, transpose)
import Data.Maybe (fromJust)
import qualified Data.Set as S
import Utility.AOC (numbers', shortestDistance, shortestPaths)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/06.txt"
    let m = HM.map (map (,1)) $ HM.fromListWith (++) $ concatMap parse $ lines contents
    let corners = HM.keys $ HM.filter ((== 2) . length) m
    -- part 1
    print $ head $ S.toList $ last $ strips m S.empty $ S.fromList corners

    -- part 2
    let ps = sortOn (\(n, _) -> fromJust $ shortestDistance m n 2026) $ zip [1, 2, 3] [(47, 30), (29, 59), (56, 35)]
    let dists = map (\(n, c) -> let (Just k, ls) = shortestPaths m n 2026 in reach c k (unchoose (genericLength ls) k)) ps
    putStrLn $ tail $ init $ show $ head $ S.toList $ head $ filter ((== 1) . S.size) $ scanl1 S.intersection dists

parse :: String -> [(Integer, [Integer])]
parse l = let (n : ns) = numbers' l in map ((n,) . pure) ns ++ map (,[n]) ns

strips m finished frontier = frontier : if S.null newFrontier then [] else strips m (S.union finished frontier) newFrontier
  where
    newFrontier = S.filter (\k -> S.notMember k finished && S.notMember k frontier) $ S.unions $ S.map (S.fromList . map fst . fromJust . (`HM.lookup` m)) frontier

reach :: (Integer, Integer) -> Integer -> Integer -> S.Set (Integer, Integer)
reach (x, y) r k =
    S.fromList [(x + k, y + (r - k)), (x + (r - k), y + k), (x - k, y + (r - k)), (x - (r - k), y + k), (x + k, y - (r - k)), (x + (r - k), y - k), (x - k, y - (r - k)), (x - (r - k), y - k)]

choose :: Integer -> Integer -> Integer
choose n k = product [1 .. n] `div` (product [1 .. k] * product [1 .. (n - k)])

unchoose :: Integer -> Integer -> Integer
unchoose c n = head $ filter ((== c) . choose n) [1 .. n `div` 2]