module Main where

-- Lazy patterns: `let (a, b) = e` makes selector thunks on `e`, resolved
-- together as soon as `e` is evaluated by anyone. Each case checks a way the
-- halves can be used: one, both, neither, nested, through a shared value,
-- and a long `span` whose first half is never read to its end.

pair :: Int -> (Int, Int)
pair n = (n * 2, n + 1)

firstOnly :: Int -> Int
firstOnly n = let (a, _) = pair n in a

both :: Int -> Int
both n = let (a, b) = pair n in a + b

neither :: Int -> Int
neither n = let (_, _) = pair n in n

nested :: Int -> Int
nested n = let ((a, b), c) = (pair n, n * 10) in a + b + c

-- The tuple is evaluated (by `seq`) before the selectors are forced.
forcedFirst :: Int -> Int
forcedFirst n = let p = pair n; (a, b) = p in p `seq` (a * b)

-- A selector's field is itself a selector: `t` of the inner pair.
chain :: Int -> Int
chain n = let (x, (y, z)) = (n, pair n) in z + y + x

-- `span` over a long list, keeping only a little of the first half.
prefix :: Int -> ([Int], Int)
prefix n = let (ys, zs) = span (< n) (iterate (+ 1) 0) in (take 3 ys, head zs)

-- Lines that are never read to the end.
firstWords :: String -> [String]
firstWords s = map (take 3) (lines s)

-- The pattern does not match: only an error when a half is used.
mismatch :: Int -> Int
mismatch n = let (x : _) = filter (> n) [1, 2, 3] in if n > 5 then 0 else x

main :: IO ()
main = do
    print (firstOnly 5, both 5, neither 5, nested 5, forcedFirst 5, chain 5)
    print (prefix 100000)
    let text = concatMap (\i -> show i ++ " is a line\n") (takeWhile (<= 20000) (iterate (+ 1) (1 :: Int)))
    print (length (firstWords text), last (firstWords text))
    print (mismatch 1, mismatch 9)
    let (evens, odds) = span even [2, 4, 6, 7, 8 :: Int]
    print odds
    print evens
