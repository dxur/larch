module Main where

-- Threads share nothing and talk over channels. A value sent (or a program
-- spawned) is copied for its receiver, so it can be anything: numbers, lazy
-- lists, functions, other channels.

upto :: Int -> Int -> [Int]
upto a b = if a > b then [] else a : upto (a + 1) b

sumList :: [Int] -> Int
sumList [] = 0
sumList (x : xs) = x + sumList xs

sumSquares :: Int -> Int -> Int
sumSquares a b = go 0 a
  where
    go acc i = if i > b then acc else go (acc + i * i) (i + 1)

-- One worker per chunk; each sends its partial result.
workers :: Chan Int -> Int -> Int -> Int -> Program ()
workers out k n i =
    if i >= k
        then return ()
        else do
            let lo = i * n + 1
            spawn (send out (sumSquares lo (lo + n - 1)))
            workers out k n (i + 1)

collect :: Chan Int -> Int -> Int -> Program Int
collect c m acc =
    if m <= 0
        then return acc
        else do
            x <- recv c
            collect c (m - 1) (acc + x)

ponger :: Chan Int -> Chan Int -> Program ()
ponger inbox out = do
    x <- recv inbox
    send out (x - 1)
    if x - 1 <= 0 then return () else ponger inbox out

rally :: Chan Int -> Chan Int -> Int -> Int -> Program Int
rally ping pong n rounds = do
    send ping n
    r <- recv pong
    if r <= 0 then return (rounds + 1) else rally ping pong (r - 1) (rounds + 1)

-- A server: requests carry the channel to answer on.
server :: Chan (Int, Chan Int) -> Program ()
server requests = do
    (x, reply) <- recv requests
    send reply (x * x)
    server requests

main :: Program ()
main = do
    args <- getArgs
    let k = length args + 2

    results <- newChan
    workers results k 1000 0
    total <- collect results k 0
    print total

    ping <- newChan
    pong <- newChan
    spawn (ponger ping pong)
    rounds <- rally ping pong (10 * k) 0
    print rounds

    lists <- newChan
    spawn (send lists (map (* 2) (upto 1 k)))
    xs <- recv lists
    print (sumList xs)

    funs <- newChan
    spawn (send funs (\x -> x * k + 1))
    f <- recv funs
    print (f 10)

    requests <- newChan
    spawn (server requests)
    answer <- newChan
    send requests (k + 5, answer)
    a <- recv answer
    print a

    putStrLn "now waiting on a channel nobody sends on"
    never <- newChan
    n <- recv never
    print (n + 0)
