module Puzzle11 where

    import Data.List (sort)

    tupleMult :: (Int, Int) -> Int
    tupleMult (a,b) = a*b

    solution :: [Int] -> Int
    solution [] = error "No numbers provided!"
    solution ls = solH ls [] [] False
        where
            solH :: [Int] -> [Int] -> [Int] -> Bool -> Int
            solH [] smallAcc largeAcc _ = tupleMult $ calcSums (reverse (sort smallAcc)) (sort largeAcc)
            solH (x:xs) smallAcc largeAcc middleFound
                | x < 1010 = solH xs (x:smallAcc) largeAcc middleFound
                | x > 1010 = solH xs smallAcc (x:largeAcc) middleFound
                | x == 1010 && middleFound = 1010*1010
                | otherwise = solH xs smallAcc largeAcc True
            
            calcSums :: [Int] -> [Int] -> (Int, Int)
            calcSums [] _ = error "No correct number pair!"
            calcSums _ [] = error "No correct number pair!"
            calcSums (x:xs) (y:ys)
                | x + y > 2020 = calcSums xs (y:ys)
                | x + y < 2020 = calcSums (x:xs) ys
                | otherwise = (x, y)