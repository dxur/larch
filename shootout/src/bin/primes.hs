module Main where

-- Primes by trial division against a lazy, self-referential list of primes.

import System.Environment (getArgs)

primes :: [Int]
primes = 2 : filter isPrime (iterate (+ 2) 3)

isPrime :: Int -> Bool
isPrime n = all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

main :: IO ()
main = do
    [a] <- getArgs
    let n = read a :: Int
    print (length (takeWhile (<= n) primes), last (takeWhile (<= n) primes))
