module Main where

-- Files and the standard streams are handles; expected failures (a missing
-- file, the end of input) are `Result` values, not exceptions.

countLines :: Handle -> Int -> Program Int
countLines h n = do
    r <- hGetLine h
    case r of
        Ok _ -> countLines h (n + 1)
        Err _ -> return n

report :: String -> Result String () -> Program ()
report what r = case r of
    Ok () -> putStrLn (what ++ ": ok")
    Err e -> putStrLn (what ++ ": " ++ e)

main :: Program ()
main = do
    args <- getArgs
    let path = "/tmp/lhc-example-files.txt"

    w <- writeFile path "first line\nsecond line\n"
    report "write" w
    a <- appendFile path ("appended with " ++ show (length args) ++ " args\n")
    report "append" a

    r <- readFile path
    case r of
        Ok s -> putStr s
        Err e -> putStrLn ("read failed: " ++ e)

    o <- openFile path
    case o of
        Err e -> putStrLn e
        Ok h -> do
            n <- countLines h 0
            putStrLn ("lines: " ++ show n)
            c <- hClose h
            report "close" c

    m <- readFile "/nonexistent/lhc/file"
    case m of
        Ok _ -> putStrLn "unexpected"
        Err e -> putStrLn ("missing file: " ++ e)

    -- `Result` is a monad: the first Err stops the rest.
    let sum3 = do
            x <- Ok 1
            y <- Ok 2
            return (x + y)
    print (fromResult 0 sum3)
    print (fromResult 0 (Err "no" >>= \x -> Ok (x + 1)))

    eputStrLn "a line on stderr"
    l <- hGetLine stdin
    case l of
        Ok s -> putStrLn ("stdin says " ++ s)
        Err e -> putStrLn e
