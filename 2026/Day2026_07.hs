module Day2026_07 where

import qualified Data.HashMap.Strict as HM
import Data.LinearProgram hiding (div, sum, (*), (+), (-))
import Data.List.Extra (nubSort)
import qualified Data.Map as M
import Data.Maybe (fromJust)
import qualified Data.Set as S
import Foreign.C.Types (CInt (..))
import Utility.AOC (floodFillWith, numbers)

main :: IO ()
main = do
    contents <- readFile "/home/miney/code/haskell/adventofcode/2026/07.txt"

    silenceGLPK
    let sol s = (putStrLn . tail . init . show =<<) $ solve' s $ relevant contents s
    -- part 1
    sol "SHOVEL"

    -- part 2
    sol "X"

-- glpk why are you so annoying
foreign import ccall unsafe "glp.h glp_term_out"
    c_glp_term_out :: CInt -> IO CInt

silenceGLPK :: IO ()
silenceGLPK = do
    _ <- c_glp_term_out 0
    return ()

parseGraph s = case words s of
    [a, "is", "at", c] -> []
    [a, "is", c, "from", b] -> [(a, [b]), (b, [a])]
    [a, "is", "between", b, "and", c] -> [(a, [b, c]), (b, [c, a]), (c, [b, a])]

relevant cs s = eqs
  where
    ns = floodFillWith (\_ _ -> True) (fromJust . (`HM.lookup` HM.fromListWith (++) (concatMap parseGraph (lines cs)))) (S.singleton s)
    eqs = concatMap (filter (all ((`elem` ns) . fst) . HM.keys . fst) . parseEq) (lines cs)

parseEq :: String -> [(HM.HashMap (String, Bool) Int, Int)]
parseEq s = case words s of
    [a, "is", "at", c] ->
        let [x, y] = numbers c
         in [ (HM.fromList [((a, False), 1)], x)
            , (HM.fromList [((a, True), 1)], y)
            ]
    [a, "is", c, "from", b] ->
        let [x, y] = numbers c
         in [ (HM.fromList [((a, False), 1), ((b, False), -1)], x)
            , (HM.fromList [((a, True), 1), ((b, True), -1)], y)
            ]
    [a, "is", "between", b, "and", c] ->
        [ (HM.fromList [((a, False), 2), ((b, False), -1), ((c, False), -1)], 0)
        , (HM.fromList [((a, True), 2), ((b, True), -1), ((c, True), -1)], 0)
        ]
    _ -> error s

solve' :: String -> [(HM.HashMap (String, Bool) Int, Int)] -> IO (Int, Int)
solve' s eqs = do
    sol <- glpSolveVars (simplexDefaults{msgLev = MsgOff}) problem
    return $ (\m -> (round $ fromJust $ M.lookup (show' (s, False)) m, round $ fromJust $ M.lookup (show' (s, True)) m)) $ snd $ fromJust $ snd sol
  where
    show' (x, y) = x ++ if y then ".y" else ".x"
    vars = map show' $ nubSort $ concatMap (HM.keys . fst) eqs
    problem = LP{direction = Max, objective = M.empty, constraints = constrs, varBounds = lfunc (Bound 0 100000), varTypes = lfunc IntVar}
    constrs = map (\(v, g) -> Constr Nothing (M.fromList $ HM.toList $ HM.mapKeys show' v) (Equ g)) eqs
    lfunc b = M.fromList $ map (,b) vars