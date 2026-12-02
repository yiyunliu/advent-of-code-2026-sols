module Main (main) where

import Data.List as L
import Data.Function ((&))
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.IO (stdin)
import Text.Read
import qualified Data.Map as M

parseInts :: T.Text -> Maybe [Int]
parseInts t = sequenceA $ (readMaybe . T.unpack) <$> T.lines t


main :: IO ()
main = do
  intsM <- parseInts <$> T.hGetContents stdin
  case intsM of
    Nothing -> pure ()
    Just ints -> do
      let counts = M.toList (M.fromListWith (+) (zip ints (repeat (1 :: Int))))
      let top3 = L.take 3 (sortOn snd counts) & fmap fst
      L.foldl' (*) 1 top3 & show & T.pack & T.putStrLn
      pure ()
