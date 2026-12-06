{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Data.Functor
import qualified Data.IntSet as IS
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Void
import System.Exit (die)
import System.IO (stdin)
import Text.Megaparsec
import qualified Text.Megaparsec.Char as C
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void T.Text

data Instr
  = Oct
  | Bksp
  | Repl Int Int
  | Div Int
  | Mul Int
  | App Int
  deriving (Show, Eq)

pInt :: Parser Int
pInt = L.decimal

pApp :: Parser Instr
pApp = App <$> pInt

pMul :: Parser Instr
pMul = Mul <$ C.char '*' <*> pInt

pRepl :: Parser Instr
pRepl = Repl <$> pInt <* C.string "->" <*> pInt

pDiv :: Parser Instr
pDiv = Div <$ C.char '/' <*> pInt

pBksp :: Parser Instr
pBksp = C.string "bksp" $> Bksp

pOct :: Parser Instr
pOct = C.string "oct" $> Oct

pInstr :: Parser Instr
pInstr = pOct <|> pBksp <|> pDiv <|> pMul <|> try pRepl <|> pApp

pInstrs :: Parser [Instr]
pInstrs = sepBy (between (C.char '[') (C.char ']') pInstr) (C.char ' ')

pFile :: Parser [Instr]
pFile = pInstrs <* many (C.char '\n') <* eof

parseInput :: T.Text -> Maybe [Instr]
parseInput = parseMaybe pFile

toRevDigits :: Int -> Int -> [Int]
toRevDigits base i =
  let r = toRevDigits' base i
   in if r == [] then [0] else r

toRevDigits' :: Int -> Int -> [Int]
toRevDigits' _ 0 = []
toRevDigits' base i = i `mod` base : toRevDigits' base (i `div` base)

toRevDecimals :: Int -> [Int]
toRevDecimals = toRevDigits 10

fromRevDecimals :: [Int] -> Int
fromRevDecimals = sum . zipWith (*) [10 ^ x | (x :: Int) <- [0 ..]]

replace :: Int -> Int -> Int -> Int
replace from to =
  fromRevDecimals . fmap (\x -> if x == from then to else x) . toRevDecimals

toOct :: Int -> Int
toOct = fromRevDecimals . toRevDigits 8

denote :: Instr -> Int -> Int
denote (Div i) = flip div i
denote (Mul i) = (* i)
denote Bksp = (`div` 10)
denote (Repl from to) = replace from to
denote Oct = toOct
denote (App i) = \j -> j * 10 + i

denote' :: Instr -> Int -> Int
denote' i n =
  let r = denote i n
   in if r >= 10000 then n else r

applyActions :: [(Int -> Int)] -> Int -> [Int]
applyActions fs i = fs <*> pure i

bfs :: [(Int -> Int)] -> Int -> IS.IntSet -> [Int] -> [Int]
bfs _ _ visited [] = IS.toList visited
bfs _ 0 visited queue = IS.toList (IS.union visited (IS.fromList queue))
bfs fs n visited queue =
  let new_nodes = IS.fromList (queue >>= applyActions fs)
      visited' = IS.union visited (IS.fromList queue)
   in bfs fs (n - 1) visited' (IS.toList (IS.difference new_nodes visited'))

solve :: [Instr] -> Int
solve = sum . (\fs -> bfs fs 3 IS.empty [0]) . fmap denote

solve' :: [Instr] -> Int
-- this is awful lol
solve' = sum . (\fs -> bfs fs (-1) IS.empty [0]) . fmap denote'

main :: IO ()
main = do
  instrsM <- parseInput <$> TIO.hGetContents stdin
  case instrsM of
    Nothing -> die "bad input"
    Just instrs -> print (solve instrs) >> print (solve' instrs)