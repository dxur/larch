-- | Handles and the standard streams.
module System.IO (
    IO,
    Handle,
    stdin,
    stdout,
    stderr,
    putChar,
    putStr,
    putStrLn,
    print,
    getLine,
    getContents,
    interact,
    readLn,
    hPutStr,
    hPutStrLn,
    hGetLine,
    hGetContents,
    hClose,
    openFile,
    createFile,
    openAppend,
    readFile,
    writeFile,
    appendFile,
) where

hPutStrLn :: Handle -> String -> IO (Result String ())
hPutStrLn h s = hPutStr h (s ++ "\n")
