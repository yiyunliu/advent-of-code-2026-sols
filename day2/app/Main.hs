module Main (main) where

import System.IO (hGetContents', stdin)
import Data.List (permutations, maximumBy)
import Data.Function((&), on)
import Data.Char (isSpace)

charToPos :: Char -> Int
charToPos 'r' = 0
charToPos 'o' = 1
charToPos 'y' = 2
charToPos 'g' = 3
charToPos 'b' = 4
charToPos 'v' = 5

distance :: [Int] -> Int
distance poses =
  zipWith (\x y -> if y == x then 6 else  (x - y) `mod` 6) poses (0:poses) & sum

-- no o in the input set
findBest :: [Int]
findBest = permutations [0,1,3,4,5] & maximumBy (compare `on` distance)

solve :: String -> Int
solve = distance . fmap charToPos

solvePart2 :: String -> Int
solvePart2 program =
  -- 5 colors. all except red has -1 penalty
  distance findBest - 6 + 6 * (length program - 4)

main :: IO ()
main = do
  program <- filter (not . isSpace) <$> hGetContents' stdin
  solve program & print
  solvePart2 program & print
  -- part 2


-- r,o,g,b,v
