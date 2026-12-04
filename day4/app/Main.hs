module Main (main) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO (stdin)
import Control.Monad (zipWithM)
import Data.Foldable (foldlM)
import Data.Maybe (isJust)

factorize :: T.Text -> [[T.Text]]
factorize t = T.chunksOf <$> szs <*> pure t
  where
    l = T.length t
    szs = [1..l]

mergeOne :: String -> String -> Maybe String
mergeOne acc t = zipWithM f acc t
  where f '?' a = Just a
        f a '?' = Just a
        f a b | a == b = Just a
              | otherwise = Nothing

merge :: [T.Text] -> Maybe String
merge = foldlM mergeOne (repeat '?') . (fmap T.unpack)

minCost :: T.Text -> Int
minCost = fst . head . filter (isJust . snd) . zip [1..] . fmap merge . factorize

totalCost :: [T.Text] -> Int
totalCost = sum . fmap minCost

parseInput :: T.Text -> [T.Text]
parseInput = filter (/= mempty) . T.lines

solve :: T.Text -> Int
solve = totalCost . parseInput

solve' :: T.Text -> Int
solve' = minCost . T.concat . parseInput

main :: IO ()
main = do
  input <- TIO.hGetContents stdin
  print (solve input)
  print (solve' input)
