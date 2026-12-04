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
        pts = S.toList trees
    in length
        [ ()
        | (x1, y1) <- pts
        , (x2, y2) <- pts
        , let dx = x2 - x1
              dy = y2 - y1
        , dx > 0
        , dy >= 0
        , S.member(x1 - dy, y1 + dx) trees
        , S.member(x2 - dy, y2 + dx) trees
        ]

main :: IO()
main = do
    input <- readFile "03.in"
    print $ countAxisSquares $ parseTrees input
