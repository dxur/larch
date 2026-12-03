module Main where

f x
  | x < 0  = "neg"
  | otherwise = "pos"

main :: IO ()
main = do
    putStrLn "hello from lhc"
    putStrLn (f 1)
