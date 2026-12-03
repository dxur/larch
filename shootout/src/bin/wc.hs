module Main where

-- wc: lines, words and characters of standard input, in one pass.

data Counts = Counts !Int !Int !Int Bool

step :: Counts -> Char -> Counts
step (Counts l w c inWord) ch
    | ch == '\n' = Counts (l + 1) w (c + 1) False
    | ch == ' ' || ch == '\t' || ch == '\r' = Counts l w (c + 1) False
    | inWord = Counts l w (c + 1) True
    | otherwise = Counts l (w + 1) (c + 1) True

count :: Counts -> String -> Counts
count k [] = k
count k (ch : rest) = let k' = step k ch in k' `seq` count k' rest

main :: IO ()
main = do
    s <- getContents
    let Counts l w c _ = count (Counts 0 0 0 False) s
    putStrLn (show l ++ " " ++ show w ++ " " ++ show c)
