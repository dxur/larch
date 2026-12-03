module Main where

-- N-queens: count all solutions (list search, backtracking).

import System.Environment (getArgs)

safe :: Int -> [Int] -> Bool
safe q qs = and (zipWith (\d c -> c /= q && abs (c - q) /= d) (iterate (+ 1) 1) qs)

place :: Int -> Int -> [[Int]]
place n 0 = [[]]
place n k = concatMap (\qs -> map (: qs) (filter (\q -> safe q qs) (enumFromTo 1 n))) (place n (k - 1))

main :: IO ()
main = do
    [a] <- getArgs
    let n = read a :: Int
    print (length (place n n))
