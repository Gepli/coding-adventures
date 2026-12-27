module Main where

import Data.Char (isSpace, ord)

main :: IO ()
main = do
    contents <- getContents
    case parseInt contents of
        Nothing -> return ()
        Just n  -> mapM_ print (solver n)

parseInt :: String -> Maybe Int
parseInt s = case dropWhile isSpace s of
    "" -> Nothing
    xs -> goPos 0 xs
  where
    goPos acc [] = Just acc
    goPos acc (c : cs)
        | c >= '0' && c <= '9' = goPos (acc * 10 + (ord c - 48)) cs
        | isSpace c            = Just acc
        | otherwise            = Nothing

solver :: Int -> [Int]
solver n
    | n <= 0    = []
    | otherwise = reverse (solverH n [])
  where
    solverH :: Int -> [Int] -> [Int]
    solverH 1 acc = 1 : acc
    solverH x acc
        | even x    = solverH (x `div` 2) (x : acc)
        | otherwise = solverH (x * 3 + 1) (x : acc)
