module Main where

fib :: Int -> Int
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

main :: Program ()
main = do
    putStrLn "hello from lhc"
    print (fib 20)
    mapM_ print (take 3 (map (* 2) [1, 2, 3, 4]))
    putStrLn "what's your name?"
    name <- getLine
    putStrLn ("hi " ++ name)
