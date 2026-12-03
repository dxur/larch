module Main where

makeList :: Int -> [Int]
makeList n = go n []
  where
    go i xs
      | i <= 0 = xs
      | otherwise = go (i - 1) (i : xs)

sumList :: [Int] -> Int
sumList xs = go xs 0
  where
    go [] acc = acc
    go (x : rest) acc = go rest (acc + x)

main :: IO ()
main = do
    args <- getArgs
    case args of
        n : _ -> print (sumList (makeList (readInt n)))
        [] -> print (sumList (makeList 10000000))
