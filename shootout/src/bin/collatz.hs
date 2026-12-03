module Main where

-- Longest Collatz chain below N: a tight strict loop.

import System.Environment (getArgs)

chain :: Int -> Int -> Int
chain acc 1 = acc
chain acc n = chain (acc + 1) (if even n then n `div` 2 else 3 * n + 1)

best :: Int -> Int -> Int -> Int -> (Int, Int)
best i n bi bl
    | i >= n = (bi, bl)
    | otherwise =
        let l = chain 1 i
         in if l > bl then best (i + 1) n i l else best (i + 1) n bi bl

main :: IO ()
main = do
    [a] <- getArgs
    print (best 1 (read a) 1 1)
