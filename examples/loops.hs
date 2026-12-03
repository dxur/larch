module Main where

countdown :: Int -> Program ()
countdown 0 = putStrLn "liftoff"
countdown n = print n >> countdown (n - 1)

echo :: Program ()
echo = do
    l <- getLine
    if l == "quit"
        then putStrLn "bye"
        else putStrLn ("> " ++ l) >> echo

main :: Program ()
main = do
    countdown 3
    args <- getArgs
    mapM_ putStrLn args
    echo
