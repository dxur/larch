module Main where

sumTo :: Int -> Int -> Int
sumTo acc n = if n == 0 then acc else sumTo (acc + n * n `rem` 7) (n - 1)

main :: Program ()
main = do
    args <- getArgs
    case args of
        [n] -> print (sumTo 0 (readInt n))
        _ -> putStrLn "usage: sum N"
