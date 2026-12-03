module Main where

-- Mandelbrot set as ASCII art in 16.16 fixed point (lhc has no Double).

import System.Environment (getArgs)

one :: Int
one = 65536

mul :: Int -> Int -> Int
mul a b = (a * b) `div` one

escape :: Int -> Int -> Int -> Int -> Int -> Int
escape cr ci zr zi i
    | i >= 200 = i
    | mul zr zr + mul zi zi > 4 * one = i
    | otherwise = escape cr ci (mul zr zr - mul zi zi + cr) (2 * mul zr zi + ci) (i + 1)

shade :: Int -> Char
shade i = " .:-=+*#%@" !! (if i >= 200 then 9 else i `mod` 9)

row :: Int -> Int -> Int -> String
row w h y = map (\x -> shade (escape (x * 3 * one `div` w - 2 * one) (y * 2 * one `div` h - one) 0 0 0)) (enumFromTo 0 (w - 1))

main :: IO ()
main = do
    [a] <- getArgs
    let w = read a :: Int
        h = w `div` 2
        rows = map (row w h) (enumFromTo 0 (h - 1))
    print (sum (map (length . filter (== '@')) rows))
    mapM_ putStrLn (take 3 (drop (h `div` 2) rows))
