module Main where

countdown :: Int -> IO ()
countdown 0 = putStrLn "liftoff"
countdown n = print n >> countdown (n - 1)

echo :: IO ()
echo = do
    l <- getLine
    if l == "quit"
        then putStrLn "bye"
        else putStrLn ("> " ++ l) >> echo

main :: IO ()
main = do
    countdown 3
    args <- getArgs
    mapM_ putStrLn args
    echo
