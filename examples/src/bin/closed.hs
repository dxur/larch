module Main where

-- Counting loops that accumulate polynomials: the compiler replaces them
-- with formulas (see compiler/lhc/src/closed.rs); the reference interpreter
-- runs them as loops. Bounds come from the arguments, so nothing is folded
-- at compile time, and they cover empty, negative and reversed ranges.

-- up, <, degree 1
sumUp :: Int -> Int -> Int -> Int
sumUp acc i n = if i < n then sumUp (acc + 3 * i + 1) (i + 1) n else acc

-- up, <=, degree 2, subtraction
squares :: Int -> Int -> Int -> Int
squares acc i n = if i <= n then squares (acc - i * i + 2 * i) (i + 1) n else acc

-- down, counter used in the exit
down :: Int -> Int -> Int -> Int
down acc i n = if n < i then down (acc + i * i * 5 - 7) (i - 1) n else acc * 1000 + i

-- !=, two accumulators
pairs :: Int -> Int -> Int -> Int -> Int
pairs s q i n = if i == n then s * 100000 + q else pairs (s + i) (q + i * i) (i + 1) n

-- wraps around: the result is modulo 2^64, like the loop
wrapping :: Int -> Int -> Int -> Int
wrapping acc i n = if i <= n then wrapping (acc + i * 4611686018427387904 + i * i * 3037000499) (i + 1) n else acc

main :: Program ()
main = do
    args <- getArgs
    let k = length args + 1
    print (sumUp 0 0 (10 * k))
    print (sumUp 5 (10 * k) 0)
    print (sumUp 0 (0 - 20 * k) (7 * k))
    print (squares 0 (0 - 5 * k) (9 * k))
    print (squares 1 4 3)
    print (down 0 (30 * k) (0 - k))
    print (down 2 (0 - k) (30 * k))
    print (pairs 0 0 (0 - 4 * k) (11 * k))
    print (wrapping 0 (0 - 50 * k) (50 * k))
