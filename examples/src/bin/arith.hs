module Main where

sumTo :: Int -> Int
sumTo n = go n 0
  where
    go i acc
      | i <= 0 = acc
      | otherwise = go (i - 1) (acc + i)

main :: IO ()
main = do
    args <- getArgs
    case args of
        n : _ -> print (sumTo (readInt n))
        [] -> print (sumTo 1000000000)
