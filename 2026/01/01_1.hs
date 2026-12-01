import qualified Data.Map as Map
import Data.Ord (Down(..))
import Data.List (sortOn)

step :: String -> Map.Map String Int -> Map.Map String Int
step key acc =
  case Map.lookup key acc of
    Nothing -> Map.insert key 1 acc
    Just n  -> Map.insert key (n + 1) acc

main :: IO()
main = do
    input <- lines <$> readFile "01.in"
    let counts = foldr step Map.empty input
    let sorted = sortOn (Down . snd) (Map.toList counts)
    print $ product . map (read . fst) . take 3 $ sorted
