module Main where

-- Standard-library pipelines. Each should compile to a loop with no
-- allocation per element; tests/stats.sh tracks what is left.

import Data.Char (isAlpha, toUpper)
import Data.List (foldl', sort)
import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    let (which, n) = case args of
            [w, a] -> (w, read a)
            _ -> ("all", 1000000)
        run w = which == "all" || which == w
    if run "filter" then print (sum (map (* 2) (filter even (enumFromTo 1 n)))) else return ()
    if run "zip" then print (foldl' (+) 0 (zipWith (*) (enumFromTo 1 n) (enumFromTo 1 n))) else return ()
    if run "iterate" then print (length (takeWhile (< n) (iterate (+ 3) 0))) else return ()
    if run "maximum" then print (maximum (map (`mod` 1000) (enumFromTo 1 n))) else return ()
    if run "chars" then print (length (filter isAlpha (map toUpper (concatMap show (enumFromTo 1 (n `div` 10)))))) else return ()
    if run "anyall" then print (any (> n) (enumFromTo 1 n), all (> 0) (enumFromTo 1 n)) else return ()
    if run "sort" then print (sum (sort (map (\i -> (i * 7919) `mod` 10007) (enumFromTo 1 (n `div` 10))))) else return ()
