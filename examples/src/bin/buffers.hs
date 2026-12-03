module Main where

-- Lists built by accumulation and then walked: compiled as buffers.

-- Producers: cons onto an accumulator, return it.
countdown :: Int -> [Int] -> [Int]
countdown i acc
    | i <= 0 = acc
    | otherwise = countdown (i - 1) (i : acc)

-- Pushes elements that must never be evaluated.
bombs :: Int -> [Int] -> [Int]
bombs i acc
    | i <= 0 = acc
    | otherwise = bombs (i - 1) (error "forced an element" : acc)

-- Skips some steps without pushing.
evens :: Int -> [Int] -> [Int]
evens i acc
    | i <= 0 = acc
    | i `rem` 2 == 0 = evens (i - 1) (i * 10 : acc)
    | otherwise = evens (i - 1) acc

-- Consumers.
total :: [Int] -> Int -> Int
total [] s = s
total (x : xs) s = total xs (s + x)

-- Not tail recursive.
total' :: [Int] -> Int
total' [] = 0
total' (x : xs) = x + total' xs

len :: [Int] -> Int -> Int
len [] n = n
len (_ : xs) n = len xs (n + 1)

-- Produces a lazy list from the walk.
scale :: [Int] -> [Int]
scale [] = []
scale (x : xs) = x * 2 : scale xs

-- The tail is used twice (as the walk's state, and in the result).
pairs :: [Int] -> [Int]
pairs [] = []
pairs (x : xs) = x : pairs xs ++ pairs xs

showList' :: [Int] -> String
showList' [] = ""
showList' (x : xs) = show x ++ " " ++ showList' xs

main :: IO ()
main = do
    args <- getArgs
    -- Sizes known only at run time (the tests pass two arguments).
    let k = length args
    print (total (countdown (98 + k) []) 0)
    print (total' (countdown (8 + k) []))
    print (len (bombs (998 + k) []) 0)
    print (total (evens (8 + k) []) 0)
    putStrLn (showList' (scale (countdown (3 + k) [])))
    putStrLn (showList' (pairs (countdown (1 + k) [])))
    print (len (countdown (k - 2) []) 0)
