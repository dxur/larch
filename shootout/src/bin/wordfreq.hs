module Main where

-- Word frequencies: the ten most common words of standard input
-- (lower-cased, letters only), with a hand-written binary search tree.

import Data.Char (isAlpha, toLower)
import Data.List (sortBy)

data Map = Tip | Bin Map String Int Map

bump :: String -> Map -> Map
bump k Tip = Bin Tip k 1 Tip
bump k (Bin l k' v r) = case compare k k' of
    LT -> Bin (bump k l) k' v r
    GT -> Bin l k' v (bump k r)
    EQ -> let v' = v + 1 in v' `seq` Bin l k' v' r

toList :: Map -> [(String, Int)] -> [(String, Int)]
toList Tip acc = acc
toList (Bin l k v r) acc = toList l ((k, v) : toList r acc)

tokens :: String -> [String]
tokens s = case dropWhile (not . isAlpha) s of
    [] -> []
    s' -> let (w, rest) = span isAlpha s' in map toLower w : tokens rest

insertAll :: Map -> [String] -> Map
insertAll m [] = m
insertAll m (w : ws) = let m' = bump w m in m' `seq` insertAll m' ws

byCount :: (String, Int) -> (String, Int) -> Ordering
byCount (a, x) (b, y) = case compare y x of
    EQ -> compare a b
    o -> o

main :: IO ()
main = do
    s <- getContents
    let m = insertAll Tip (tokens s)
        top = take 10 (sortBy byCount (toList m []))
    mapM_ (\(w, n) -> putStrLn (show n ++ " " ++ w)) top
