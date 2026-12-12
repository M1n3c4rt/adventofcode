module Day2026_12 where

import Data.Bifunctor (Bifunctor (first))
import qualified Data.HashMap.Strict as HM
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes, fromJust, fromMaybe)
import Utility.AOC (enumerateHM, neighbours4, shortestDistance)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/12.txt"
    -- part 1
    print $ subtract 1 $ snd $ head $ fromJust $ HM.lookup ((0, 0), (1, 0)) $ fromJust $ HM.lookup 'T' $ recs 9 $ HM.fromList $ parse $ splitOn "\n\n" contents

-- part 2
-- gg!

parse :: [String] -> [(Char, (HM.HashMap (Int, Int) Char, HM.HashMap Node [(Node, Int)]))]
parse [] = []
parse (x : y : z : zs) = (name, (r, compress $ toGraph m)) : parse zs
  where
    name = head $ init $ init $ tail $ last $ words x
    r = enumerateHM y
    m = enumerateHM z

type Node = ((Int, Int), (Int, Int))
toGraph :: HM.HashMap (Int, Int) Char -> HM.HashMap Node [(Node, Int)]
toGraph m = HM.fromListWith (++) $ concat $ HM.elems $ HM.mapMaybeWithKey helper m
  where
    helper :: (Int, Int) -> Char -> Maybe [(Node, [(Node, Int)])]
    helper c v = case v of
        '#' -> Nothing
        _ ->
            Just $
                (\l -> [((min a c, max a c), [((min b c, max b c), 1) | b <- l, a /= b]) | a <- l]) $
                    filter ((== '.') . fromMaybe '.' . (`HM.lookup` m)) $
                        neighbours4 c

compress :: HM.HashMap Node [(Node, Int)] -> HM.HashMap Node [(Node, Int)]
compress m = HM.fromListWith (++) $ catMaybes [(mapEnds a,) . pure . (mapEnds b,) <$> shortestDistance m a b | a <- ends, b <- ends, a /= b]
  where
    g = 19
    d = g `div` 2
    ends = [((-1, d), (0, d)), ((d, g - 1), (d, g)), ((d, -1), (d, 0)), ((g - 1, d), (g, d))]
    mapEnds a
        | a == ((-1, d), (0, d)) = ((-1, 0), (0, 0))
        | a == ((d, g - 1), (d, g)) = ((0, 0), (0, 1))
        | a == ((d, -1), (d, 0)) = ((0, -1), (0, 0))
        | a == ((g - 1, d), (g, d)) = ((0, 0), (1, 0))

shift :: (Int, Int) -> HM.HashMap Node [(Node, Int)] -> HM.HashMap Node [(Node, Int)]
shift (cx, cy) m = HM.mapKeys f $ HM.map (map (first f)) m
  where
    f' (x, y) = (cx + x, cy + y)
    f (a, b) = (f' a, f' b)

recs :: Int -> HM.HashMap Char (HM.HashMap (Int, Int) Char, HM.HashMap Node [(Node, Int)]) -> HM.HashMap Char (HM.HashMap Node [(Node, Int)])
recs 0 m = HM.map snd m
recs n m = HM.map (compress . foldr (HM.unionWith (++)) HM.empty . HM.elems . HM.mapWithKey (\k c -> shift k $ fromJust $ HM.lookup c (recs (n - 1) m)) . fst) m