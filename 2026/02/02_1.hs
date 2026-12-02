import Data.List (foldl')
import qualified Data.Map as Map

calcDist :: Char -> Char -> Int
calcDist pos dest =
    let charMapping = Map.fromList [('r', 0), ('o', 1), ('y', 2), ('g', 3), ('b', 4), ('v', 5)]
        p = charMapping Map.! pos
        d = charMapping Map.! dest
    in ((d - p - 1) `mod` 6) + 1

totalDist :: String -> Int
totalDist chars =
    let (_, total) = foldl' step ('r', 0) chars
    in total
  where
    step (pos, acc) dest = (dest, acc + calcDist pos dest)

main :: IO()
main = do
    input <- readFile "02.in"
    print $ totalDist input
