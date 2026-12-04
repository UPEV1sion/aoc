import qualified Data.Set as S
import Data.List (foldl')

parseTrees :: String -> S.Set (Int, Int)
parseTrees input =
    S.fromList
        [ (x, y)
        | (y, line) <- zip [0..] (lines input)
        , (x, ch)   <- zip [0..] line
        , ch == '#'
        ]

countAxisSquares :: S.Set (Int, Int) -> Int
countAxisSquares trees =
    let
        xs = fst <$> (S.toList trees)
        ys = snd <$> (S.toList trees)
        maxX = maximum xs
        maxY = maximum ys
    in length
        [ ()
        | (x, y) <- S.toList trees
        , d <- [1 .. max (maxX - x) (maxY - y)]
        , S.member (x + d, y) trees
        , S.member (x, y + d) trees
        , S.member (x + d, y + d) trees
        ]

main :: IO()
main = do
    input <- readFile "03.in"
    print $ countAxisSquares $ parseTrees input
