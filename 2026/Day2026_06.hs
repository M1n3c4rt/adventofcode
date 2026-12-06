module Day2026_06 where

import qualified Data.HashMap.Strict as HM
import Data.List (sort, sortOn)
import Data.Maybe (fromJust, mapMaybe)
import Debug.Trace (traceShow, traceShowId)
import Utility.AOC (neighbours4, numbers')

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/06.txt"
    let a : b : sol = reverse $ takeWhile (not . null) $ iterate cull $ HM.fromListWith (++) $ concatMap parse $ lines contents
    -- part 1
    print $ head $ HM.keys a

    -- part 2 (need to extract answer manually)
    print $ check (foldl expand (start b) sol) (HM.fromListWith (++) (concatMap parse (lines contents)))
    print $ map (`HM.lookup` (foldl expand (start b) sol)) [1, 2, 3, 2026]

parse :: String -> [(Int, [Int])]
parse l = let (n : ns) = numbers' l in map ((n,) . pure) ns ++ map (,[n]) ns

cull :: HM.HashMap Int [Int] -> HM.HashMap Int [Int]
cull m = let m' = HM.filter ((<= 3) . length) m in HM.map (filter (`notElem` HM.keys m')) $ HM.filter ((> 3) . length) m

start :: HM.HashMap Int [Int] -> HM.HashMap Int (Int, Int)
start m = HM.fromList [cx, ca, cb, cc, cd, ci, cj, ck, cl]
  where
    [x] = HM.keys $ HM.filter ((== 4) . length) m
    [a, b, c, d] = HM.keys $ HM.filter ((== 3) . length) m
    [i, j, k, l] = HM.keys $ HM.filter ((== 2) . length) m

    cx = (x, (0, 0))
    ca = (a, (0, 1))
    ci = (head $ filter ((a `elem`) . fromJust . (`HM.lookup` m)) [i, j, k, l], (1, 1))
    cb = (head $ filter ((fst ci `elem`) . fromJust . (`HM.lookup` m)) [b, c, d], (1, 0))
    cj = (head $ filter ((fst cb `elem`) . fromJust . (`HM.lookup` m)) $ filter (`notElem` [fst ci]) [i, j, k, l], (1, -1))
    cc = (head $ filter ((fst cj `elem`) . fromJust . (`HM.lookup` m)) $ filter (`notElem` [fst cb]) [b, c, d], (0, -1))
    ck = (head $ filter ((fst cc `elem`) . fromJust . (`HM.lookup` m)) $ filter (`notElem` [fst ci, fst cj]) [i, j, k, l], (-1, -1))
    cd = (head $ filter ((fst ck `elem`) . fromJust . (`HM.lookup` m)) $ filter (`notElem` [fst cb, fst cc]) [b, c, d], (-1, 0))
    cl = (head $ filter ((fst cd `elem`) . fromJust . (`HM.lookup` m)) $ filter (`notElem` [fst ci, fst cj, fst ck]) [i, j, k, l], (-1, 1))

expand :: HM.HashMap Int (Int, Int) -> HM.HashMap Int [Int] -> HM.HashMap Int (Int, Int)
expand grid m = HM.foldlWithKey addCorner (traceShowId $ HM.foldlWithKey addEdge' nedgeMap cedges) corners
  where
    edges = HM.filter ((== 3) . length) m
    corners = HM.filter ((== 2) . length) m
    cedges = traceShowId $ HM.filter (any (`elem` HM.keys corners)) edges
    nedges = traceShowId $ HM.filter (all (`notElem` HM.keys corners)) edges
    nedgeMap = traceShowId $ HM.foldlWithKey addEdge grid nedges

    addEdge g' k ks =
        let
            x = head $ filter (`notElem` HM.elems g') $ neighbours4 $ head $ mapMaybe (`HM.lookup` grid) ks
         in
            HM.insert k x g'

    addEdge' g' k ks =
        let
            base = head $ mapMaybe (`HM.lookup` grid) ks
            candidates = filter (`notElem` HM.elems g') $ neighbours4 $ head $ mapMaybe (`HM.lookup` grid) ks
            f c = (> 1) $ length $ filter (`elem` neighbours4 c) $ mapMaybe (`HM.lookup` g') ks
            x = head $ filter f candidates
         in
            HM.insert k x g'

    addCorner g' k ks =
        let
            [(x1, y1), (x2, y2)] = mapMaybe (`HM.lookup` g') ks
            x = head $ filter (`notElem` HM.elems g') $ [(x1, y2), (x2, y1)]
         in
            HM.insert k x g'

check grid m = all f (HM.keys m)
  where
    f k =
        let
            ks = fromJust $ HM.lookup k m
            c = fromJust $ HM.lookup k grid
         in
            all ((`elem` neighbours4 c) . fromJust . (`HM.lookup` grid)) ks
                || error (unwords [show k, show c, show $ sort (neighbours4 c), show $ sort (map (fromJust . (`HM.lookup` grid)) ks)])