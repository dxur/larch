module Main where

-- Exercises memory management: values with several consumers, thunks forced
-- from more than one place, closures and partial applications, cyclic data,
-- and a scrutinee that is still used after it is matched. Sizes depend on
-- the arguments, so the work happens at run time, not in the compiler.

upto :: Int -> Int -> [Int]
upto a b = if a > b then [] else a : upto (a + 1) b

sumList :: [Int] -> Int
sumList = go 0
  where
    go acc [] = acc
    go acc (x : xs) = go (acc + x) xs

-- The list is consumed twice: it must survive the first traversal.
twiceSum :: [Int] -> Int
twiceSum xs = sumList xs + sumList (map (* 2) xs)

-- The scrutinee is used again after the match.
headOr :: Int -> [Int] -> [Int]
headOr d xs = case xs of
    [] -> [d]
    (y : _) -> y : xs

-- A shared thunk, forced by both branches of the result.
shared :: Int -> (Int, Int)
shared n = let s = sumList (upto 1 n) in (s, s + 1)

-- Closures capturing shared values; partial application.
adders :: Int -> [Int -> Int]
adders k = map (\i x -> x + i * k) (upto 1 5)

applyAll :: [Int -> Int] -> Int -> [Int]
applyAll fs x = map (\f -> f x) fs

-- Cyclic data (a recursive binding of data): finite prefix only.
cycleList :: [Int] -> [Int]
cycleList xs = let ys = xs ++ ys in ys

-- A local recursive function capturing a variable.
countDown :: Int -> Int -> [Int]
countDown step n = go n
  where
    go m = if m <= 0 then [] else m : go (m - step)

-- Strings: built, shared, compared.
greeting :: String -> String
greeting name = let hello = "hello, " ++ name in hello ++ " / " ++ hello

concatArgs :: [String] -> String
concatArgs [] = "lhc"
concatArgs (a : as) = a ++ concatArgs as

showInts :: [Int] -> String
showInts [] = "[]"
showInts (x : xs) = "[" ++ show x ++ go xs
  where
    go [] = "]"
    go (y : ys) = "," ++ show y ++ go ys

main :: Program ()
main = do
    args <- getArgs
    let k = length args + 1
    let xs = upto 1 (333 * k)
    print (twiceSum xs)
    print (sumList xs)
    putStrLn (showInts (headOr 0 (upto 5 (4 + k))))
    putStrLn (showInts (headOr 9 []))
    case shared (33 * k) of
        (a, b) -> print (a + b)
    putStrLn (showInts (applyAll (adders k) 7))
    putStrLn (showInts (take (2 * k) (cycleList [1, k, 3])))
    putStrLn (showInts (countDown k 10))
    putStrLn (greeting (concatArgs args))
    let big = upto 1 (70000 * k)
    print (length big + sumList big)
    print (length (show (sumList (map (\x -> x * x) (upto 1 (1000 * k))))))
