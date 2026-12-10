{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}

module Day2026_10 where

import qualified Data.HashMap.Strict as HM
import qualified Data.Heap as H
import Data.List.Extra (splitOn)
import Data.Maybe (fromJust, isJust, mapMaybe)
import qualified Data.Set as S
import Utility.AOC (Hashable, enumerateHM, neighbours4, shortestDistance)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/10.txt"

    -- part 1
    print $ product $ map (sum . resolve . toGraph . enumerateHM) $ splitOn "\n\n" contents

    -- part 2
    print $ product $ map (resolve' . toGraph . enumerateHM) $ splitOn "\n\n" contents

toGraph :: HM.HashMap (Int, Int) Char -> (S.Set (Int, Int), S.Set (Int, Int), HM.HashMap (Int, Int) [((Int, Int), Int)])
toGraph m = (starts,ends,) $ HM.filter (not . null) $ HM.mapWithKey helper m
  where
    starts = S.fromList $ HM.keys $ HM.filter (== '@') m
    ends = S.fromList $ HM.keys $ HM.filter (== 'S') m
    helper c v = case v of
        '#' -> []
        _ -> map (,1) $ filter ((\case Nothing -> False; Just '#' -> False; _ -> True) . (`HM.lookup` m)) $ neighbours4 c

resolve :: (S.Set (Int, Int), S.Set (Int, Int), HM.HashMap (Int, Int) [((Int, Int), Int)]) -> [Int]
resolve (starts, ends, graph) =
    map
        ( \s ->
            case mapMaybe (shortestDistance graph s) $ S.toList ends of
                [x] -> x
                x -> error $ show x
        )
        (S.toList starts)

resolve' :: (S.Set (Int, Int), S.Set (Int, Int), HM.HashMap (Int, Int) [((Int, Int), Int)]) -> Int
resolve' (ss, es, graph) = fromJust $ aStar ss es neighbours h
  where
    neighbour cs (dx, dy) =
        S.map
            ( \(x, y) ->
                let Just ns = map fst <$> HM.lookup (x, y) graph
                 in if (x + dx, y + dy) `elem` ns then (x + dx, y + dy) else (x, y)
            )
            cs
    neighbours cs = filter (/= cs) $ map (neighbour cs) (neighbours4 (0, 0))

    h' = HM.mapWithKey (\c _ -> fromJust $ minimum $ S.filter isJust $ S.map (shortestDistance graph c) es) graph
    h cs = fromJust $ maximum $ S.map (`HM.lookup` h') cs

aStar :: (Hashable a) => a -> a -> (a -> [a]) -> (a -> Int) -> Maybe Int
aStar start end neighbours h = update startDists startOpen
  where
    createMinPrioHeap :: (Ord a1) => (a1, a) -> H.MinPrioHeap a1 a
    createMinPrioHeap = H.singleton

    startDists = HM.singleton start 0
    hscore dists n = (h n +) <$> HM.lookup n dists
    startOpen = createMinPrioHeap (h start, start)

    update dists heap = case H.view heap of
        Nothing -> Nothing
        Just ((prio, cs), h') ->
            let Just d = HM.lookup cs dists
                ns = filter (\n -> case HM.lookup n dists of Nothing -> True; Just d' -> d + 1 < d') $ neighbours cs
                newDists = foldr (\n acc -> HM.insert n (d + 1) acc) dists ns
                newHeap = foldr (\n acc -> H.insert (h n + d + 1, n) acc) h' ns
             in if cs == end
                    then Just d
                    else
                        update newDists newHeap