module Main where

import Data.Char (isSpace, ord)
import Data.List (foldl', sort)

parseInts :: String -> [Int]
parseInts s = case dropWhile isSpace s of
  "" -> []
  xs -> goPos 0 xs
  where
    goPos acc [] = [acc]
    goPos acc (c : cs)
      | c >= '0' && c <= '9' = goPos (acc * 10 + (ord c - 48)) cs
      | otherwise = acc : parseInts cs

solver :: Int -> [Int] -> Int
solver n ls = (midIdx * middleValue - sumLeft) + (sumRight - (n - midIdx) * middleValue)
  where
    sorted = sort ls
    midIdx = (n - 1) `div` 2
    (left, middleValue : rightRest) = splitAt midIdx sorted
    sumLeft = foldl' (+) 0 left
    sumRight = foldl' (+) middleValue rightRest

main :: IO ()
main = do
  contents <- getContents
  case parseInts contents of
    (n : xs) -> print (solver n (take n xs))
    [] -> return ()
