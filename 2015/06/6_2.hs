import System.IO (readFile)
import Text.ParserCombinators.ReadP
import Data.Char (isDigit)
import Data.List (foldl')
import Control.Applicative ((<|>))

data Action = TurnOn | TurnOff | Toggle 
  deriving (Show, Eq)

data Rect = Rect
  { minX :: !Int
  , minY :: !Int
  , maxX :: !Int
  , maxY :: !Int
  } deriving (Show, Eq)

data Instruction = Instruction !Action !Rect
  deriving (Show, Eq)

number :: ReadP Int
number = read <$> munch1 isDigit

coord :: ReadP (Int, Int)
coord = ((,) <$> number <* char ',') <*> number

action :: ReadP Action
action = (TurnOn  <$ string "turn on ")
  <|> (TurnOff <$ string "turn off ")
  <|> (Toggle  <$ string "toggle ") 

parseLine :: String -> Instruction
parseLine line = case readP_to_S (p <* eof) line of
  [(instr, "")] -> instr
  _             -> error $ "Invalid input line: " ++ line
  where
    p = do
      act <- action
      (x1, y1) <- coord
      _ <- string " through "
      (x2, y2) <- coord
      pure $ Instruction act (Rect x1 y1 x2 y2) 

parseFile :: FilePath -> IO [Instruction]
parseFile filePath = do
  content <- readFile filePath
  pure $ map parseLine (filter (not . null) (lines content))

inRect :: (Int, Int) -> Rect -> Bool
inRect (x, y) (Rect x1 y1 x2 y2) =
  x >= x1 && x <= x2 && y >= y1 && y <= y2

applyInstruction :: (Int, Int) -> Int -> Instruction -> Int
applyInstruction coord current (Instruction act rect)
  | inRect coord rect = case act of
      TurnOn  -> current + 1
      TurnOff -> max 0 (current - 1)
      Toggle  -> current + 2
  | otherwise = current

finalState :: [Instruction] -> (Int, Int) -> Int
finalState instrs coord = foldl' (applyInstruction coord) 0 instrs

solve :: [Instruction] -> Int
solve instrs = sum
  [ finalState instrs (x, y)
  | x <- [0..999]
  , y <- [0..999]
  ]

main :: IO ()
main = do
  instructions <- parseFile "6.in"
  print $ solve $ instructions 
