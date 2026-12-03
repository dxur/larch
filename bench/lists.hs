module Main where

upto :: Int -> Int -> [Int]
upto a b = if a > b then [] else a : upto (a + 1) b

sumList :: Int -> [Int] -> Int
sumList acc [] = acc
sumList acc (x : xs) = sumList (acc + x) xs

main :: Program ()
main = do
    args <- getArgs
    case args of
        [n] -> print (sumList 0 (map (* 3) (upto 1 (readInt n))))
        _ -> putStrLn "usage: lists N"
