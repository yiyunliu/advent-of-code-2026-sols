module Main (main) where

import Data.Function ((&))
import qualified Data.Text as T
import System.IO (stdin)
import System.Exit (die)
import qualified Data.Text.IO as TIO

import qualified Data.Vector as V

data Cell = Tree | Empty
  deriving (Show, Eq)

type Grid = V.Vector (V.Vector Cell)

parseChar :: Char -> Maybe Cell
parseChar '#' = Just Tree
parseChar '.' = Just Empty
parseChar _ = Nothing

parseLine :: T.Text -> Maybe (V.Vector Cell)
parseLine t = traverse parseChar (T.unpack t) & fmap V.fromList

parseGrid :: T.Text -> Maybe Grid
parseGrid t = do
  t & T.lines & filter (/= mempty) & traverse parseLine & fmap V.fromList


points :: Grid -> [(Int,Int)]
points g  =
  [(x,y) | x <- [0..h-1], y <- [0..w-1]]
  where w = width g
        h = height g

inRange :: Grid -> (Int, Int) -> Bool
inRange g (x, y) = x < h && y < w && x >= 0 && y >= 0
  where w = width g
        h = height g


pointSquares :: Grid -> (Int, Int) -> Int
pointSquares g (x,y)
  | g V.! x V.! y == Tree =
    takeWhile (\d -> inRange g (x+d,y+d)) [1..] &
    fmap squarePoints &
    filter (all (\(x0,y0) -> g V.! x0 V.! y0 == Tree)) &
    length
  | otherwise =
    0
    where squarePoints d = [(x+d,y),(x,y+d),(x+d,y+d)]

pointSquares' :: Grid -> (Int, Int) -> Int
pointSquares' g p@(x,y)
  | g V.! x V.! y == Tree =
    vectors g p &
    fmap squarePoints &
    filter (all (inRange g)) &
    filter (all (\(x0,y0) -> g V.! x0 V.! y0 == Tree)) &
    length
  | otherwise =
    0
    where squarePoints (a,b) = [(x+a,y+b),(x-b,y+a),(x+a-b,y+b+a)]


vectors :: Grid -> (Int, Int) -> [(Int, Int)]
vectors g (x,y) = [(x0-x,y0-y) | x0 <- [(x+1)..(h-1)], y0 <- [(y+1)..(w-1)]]
  where w = width g
        h = height g


numSquares :: Grid -> Int
numSquares g = points g & fmap (pointSquares g) & sum

numSquares' :: Grid -> Int
numSquares' g = points g & fmap (pointSquares' g) & sum

width :: Grid -> Int
width = V.length . V.head

height :: Grid -> Int
height = V.length

main :: IO ()
main = do
  gridM <- parseGrid <$> TIO.hGetContents stdin
  case gridM of
    Nothing -> die "Failed to parse grid"
    Just(grid) -> do
      print (numSquares grid)
      print (numSquares' grid + numSquares grid)
