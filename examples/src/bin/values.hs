module Main where
nats :: [Int]
nats = go 0 where go n = n : go (n + 1)

twice :: Program () -> Program ()
twice p = p >> p

classify :: Int -> String
classify 0 = "zero"
classify 1 = "one"

main :: Program ()
main = do
    let greet = putStrLn "same program value, run again"
    twice greet
    print (length (take 100000 nats))
    args <- getArgs
    mapM_ putStrLn args
    putStrLn (classify 1)
    putStrLn (classify 7)
    putStrLn "unreachable"
