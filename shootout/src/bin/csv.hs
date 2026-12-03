module Main where

-- CSV report: an access log as `timestamp,user,method,path,status,bytes,ms`.
-- Prints request count, total bytes, error rate, p50/p99 latency, and
-- bytes per HTTP status.

import Data.List (sort)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, []) -> [a]
    (a, _ : rest) -> a : splitOn c rest

data Row = Row Int Int Int -- status, bytes, ms

parse :: String -> Row
parse line = case splitOn ',' line of
    [_, _, _, _, st, by, ms] -> Row (read st) (read by) (read ms)
    _ -> Row 0 0 0

addStatus :: Int -> Int -> [(Int, Int)] -> [(Int, Int)]
addStatus st b [] = [(st, b)]
addStatus st b ((k, v) : rest)
    | k == st = let v' = v + b in v' `seq` (k, v') : rest
    | otherwise = (k, v) : addStatus st b rest

data Acc = Acc !Int !Int !Int [(Int, Int)]

go :: Acc -> [Row] -> Acc
go a [] = a
go (Acc n b e per) (Row st by _ : rows) =
    let a' = Acc (n + 1) (b + by) (if st >= 500 then e + 1 else e) (addStatus st by per)
     in a' `seq` go a' rows

main :: IO ()
main = do
    s <- getContents
    let rows = map parse (drop 1 (lines s))
        Acc n b e per = go (Acc 0 0 0 []) rows
        lat = sort (map (\(Row _ _ ms) -> ms) rows)
        pct p = lat !! ((n * p) `div` 100)
    putStrLn ("requests " ++ show n)
    putStrLn ("bytes " ++ show b)
    putStrLn ("errors/10k " ++ show ((e * 10000) `div` n))
    putStrLn ("p50 " ++ show (pct 50) ++ "ms p99 " ++ show (pct 99) ++ "ms")
    mapM_ (\(k, v) -> putStrLn (show k ++ " " ++ show v)) (sort per)
