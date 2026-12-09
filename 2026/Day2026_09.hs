{-# LANGUAGE LambdaCase #-}

module Day2026_09 where

import qualified Data.DisjointSet as DS
import qualified Data.HashMap.Strict as HM
import Data.List (sort)
import Data.Maybe (fromJust, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Debug.Trace (trace)
import Utility.AOC (enumerateHM, neighbours4, prettyPrintHM)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/09.txt"
    let m = stop $ iterate resolve $ HM.mapWithKey toGraph $ enumerateHM contents
    -- part 1
    print $ sum $ HM.mapWithKey posFac m

    -- part 2
    print $ sum $ HM.mapWithKey posFac $ fromJust $ backtrack (HM.size $ HM.filter (/= Just []) m) (clumps $ HM.keys $ HM.filter isNothing m) m

-- print $ cyc S.empty (0, 0) $ HM.mapWithKey toGraph $ enumerateHM contents

toGraph :: (Int, Int) -> Char -> Maybe [(Int, Int)]
toGraph (x, y) c = case c of
    '#' -> Just []
    '|' -> Just [(x, y + 1), (x, y - 1)]
    '-' -> Just [(x + 1, y), (x - 1, y)]
    'F' -> Just [(x + 1, y), (x, y + 1)]
    '7' -> Just [(x - 1, y), (x, y + 1)]
    'L' -> Just [(x + 1, y), (x, y - 1)]
    'J' -> Just [(x - 1, y), (x, y - 1)]
    '.' -> Nothing

resolve :: HM.HashMap (Int, Int) (Maybe [(Int, Int)]) -> HM.HashMap (Int, Int) (Maybe [(Int, Int)])
resolve m = HM.mapWithKey helper m
  where
    helper :: (Int, Int) -> Maybe [(Int, Int)] -> Maybe [(Int, Int)]
    helper (x, y) Nothing = case (filter ((\case Just (Just cs) -> (x, y) `elem` cs; _ -> False) . (`HM.lookup` m)) ns, filter ((\case Just Nothing -> True; _ -> False) . (`HM.lookup` m)) ns) of
        ([a, b], _) -> Just [a, b]
        ([], [a, b]) -> Just [a, b]
        ([a], [b]) -> Just [a, b]
        _ -> Nothing
      where
        ns = neighbours4 (x, y)
    helper _ v = v

stop (x : y : ys) = if x == y then x else stop (y : ys)

posFac _ Nothing = 0
posFac (x, y) (Just ns) =
    (1 + y + 1000 * x) * case sort (map (\(x', y') -> (x' - x, y' - y)) ns) of
        [] -> 0
        [(0, -1), (0, 1)] -> 2
        [(-1, 0), (1, 0)] -> 3
        [(0, 1), (1, 0)] -> 5
        [(-1, 0), (0, 1)] -> 7
        [(0, -1), (1, 0)] -> 11
        [(-1, 0), (0, -1)] -> 13
        s -> error $ show s

toChar _ Nothing = '█'
toChar (x, y) (Just ns) =
    case sort (map (\(x', y') -> (x' - x, y' - y)) ns) of
        [] -> ' '
        [(0, -1), (0, 1)] -> '│'
        [(-1, 0), (1, 0)] -> '─'
        [(0, 1), (1, 0)] -> '┌'
        [(-1, 0), (0, 1)] -> '┐'
        [(0, -1), (1, 0)] -> '└'
        [(-1, 0), (0, -1)] -> '┘'
        s -> error $ show s

data Cyc = Invalid | Open | Cycle Int deriving (Show, Eq)
cyc :: S.Set (Int, Int) -> (Int, Int) -> HM.HashMap (Int, Int) (Maybe [(Int, Int)]) -> Cyc
cyc visited c m = case HM.lookup c m of
    Just (Just cs) ->
        if all
            ( \c' ->
                (c' `elem` cs)
                    == (\case Nothing -> False; Just Nothing -> c' `elem` cs; Just (Just cs') -> c `elem` cs') (HM.lookup c' m)
            )
            (neighbours4 c)
            then case filter (`S.notMember` visited) cs of v : _ -> (\case Cycle n -> Cycle (n + 1); x -> x) $ cyc (S.insert c visited) v m; [] -> Cycle 1
            else Invalid
    Just Nothing -> Open
    Nothing -> Invalid

backtrack :: Int -> [(Int, Int)] -> HM.HashMap (Int, Int) (Maybe [(Int, Int)]) -> Maybe (HM.HashMap (Int, Int) (Maybe [(Int, Int)]))
backtrack s [] m = Just m
backtrack s (b : blanks) m = case ms of
    [] -> Nothing
    _ -> listToMaybe $ mapMaybe (backtrack s blanks) ms
  where
    ms = map (stop . iterate resolve) $ filter ((`elem` [Open, Cycle s]) . cyc S.empty b) $ map (\c -> HM.insert b (toGraph b c) m) ['|', '-', 'F', '7', 'L', 'J']

clumps :: [(Int, Int)] -> [(Int, Int)]
clumps = concat . DS.toLists . foldr helper DS.empty
  where
    helper :: (Int, Int) -> DS.DisjointSet (Int, Int) -> DS.DisjointSet (Int, Int)
    helper c acc = case filter (\c' -> isJust $ DS.representative c' acc) $ neighbours4 c of
        [] -> DS.insert c acc
        cs -> foldr (DS.union c) acc cs