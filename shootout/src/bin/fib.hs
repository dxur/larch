module Main where

-- Naive doubly recursive Fibonacci: calls and Int arithmetic.

import System.Environment (getArgs)

fib :: Int -> Int
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

main :: IO ()
main = do
    [a] <- getArgs
    print (fib (read a))
