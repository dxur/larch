module Main where

-- tr-style filter: ROT13 standard input to standard output.

rot :: Char -> Char
rot c
    | c >= 'a' && c <= 'z' = toEnum ((fromEnum c - 97 + 13) `mod` 26 + 97)
    | c >= 'A' && c <= 'Z' = toEnum ((fromEnum c - 65 + 13) `mod` 26 + 65)
    | otherwise = c

main :: IO ()
main = interact (map rot)
