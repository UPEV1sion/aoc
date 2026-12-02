import Data.List (foldl')
import qualified Data.Map as Map

calcDist :: Char -> Char -> Int
calcDist pos dest =
    let charMapping = Map.fromList [('r', 0), ('o', 1), ('y', 2), ('g', 3), ('b', 4), ('v', 5)]
        p = charMapping Map.! pos
        d = charMapping Map.! dest
    in ((d - p - 1) `mod` 6) + 1

buildFreqTab :: String -> Map.Map Char Int
buildFreqTab input = foldl' step Map.empty input
    where 
        step map c = case Map.lookup c map of
            Just v -> Map.insert c (v + 1) map
            Nothing -> Map.insert c 0 map

main :: IO()
main = do
    input <- readFile "02.in"
    print $ sum (buildFreqTab input) * 6 + 5 * 5
