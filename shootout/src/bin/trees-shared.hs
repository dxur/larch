module Main where

-- Binary trees, materialised: like trees.hs, but each tree is read by two
-- different consumers (a node count and a depth-first sum), so it has to
-- exist in memory: allocation and freeing, not deforestation.

import System.Environment (getArgs)

data Tree = Nil | Node Int Tree Tree

make :: Int -> Int -> Tree
make i 0 = Node i Nil Nil
make i d = Node i (make i (d - 1)) (make i (d - 1))

check :: Tree -> Int
check Nil = 0
check (Node i l r) = 1 + (i `mod` 2) + check l + check r

sumChecks :: Int -> Int -> Int -> Int
sumChecks d i acc = if i == 0 then acc else sumChecks d (i - 1) (acc + both (make i d))

both :: Tree -> Int
both t = check t + leftmost t

leftmost :: Tree -> Int
leftmost Nil = 0
leftmost (Node i l _) = i + leftmost l

main :: IO ()
main = do
    [a] <- getArgs
    let n = read a :: Int
        long = make 0 n
        depths = takeWhile (<= n) (iterate (+ 2) 4)
        line d =
            let iters = 2 ^ (n - d + 4)
             in show iters ++ "\t trees of depth " ++ show d ++ "\t check: " ++ show (sumChecks d iters 0)
    putStrLn ("stretch tree of depth " ++ show (n + 1) ++ "\t check: " ++ show (both (make 0 (n + 1))))
    mapM_ (putStrLn . line) depths
    putStrLn ("long lived tree of depth " ++ show n ++ "\t check: " ++ show (both long))
