module Main where

fib :: Int -> Int
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

main :: Program ()
main = do
    args <- getArgs
    case args of
        [n] -> print (fib (readInt n))
        _ -> putStrLn "usage: fib N"
