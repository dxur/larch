module Main where

upto :: Int -> Int -> [Int]
upto a b = if a > b then [] else a : upto (a + 1) b

-- Building text: a line per number.
render :: [Int] -> String
render [] = []
render (i : is) = "item " ++ show i ++ "\n" ++ render is

-- Scanning text: words are runs of characters other than ' ' and '\n'.
countWords :: String -> Int
countWords s = go False 0 s
  where
    go _ n [] = n
    go inWord n (c : cs)
        | c == ' ' || c == '\n' = go False n cs
        | inWord = go True n cs
        | otherwise = go True (n + 1) cs

main :: IO ()
main = do
    args <- getArgs
    case args of
        [mode, n] ->
            if mode == "render"
                then putStr (render (upto 1 (readInt n)))
                else print (countWords (render (upto 1 (readInt n))))
        _ -> putStrLn "usage: strings render|words N"
