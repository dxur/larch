module Main where

-- grep -c / -n: lines of standard input containing a pattern.

import Data.List (isInfixOf)
import System.Environment (getArgs)

main :: IO ()
main = do
    [pat] <- getArgs
    s <- getContents
    let hits = filter (\(_, l) -> pat `isInfixOf` l) (zip (iterate (+ 1) (1 :: Int)) (lines s))
    print (length hits)
    mapM_ (\(i, l) -> putStrLn (show i ++ ":" ++ l)) (take 5 hits)
