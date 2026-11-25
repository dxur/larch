{- | Cargo-style terminal output: right-aligned green status verbs on stderr,
plus warnings and a single error type used across larch.
-}
module Larch.Term (
    LarchError (..),
    throwLarch,
    status,
    statusCyan,
    warn,
    note,
    errorMsg,
    colorEnabled,
) where

import Control.Exception (Exception, throwIO)
import System.Environment (lookupEnv)
import System.IO

{- | A user-facing failure. The message is printed as @error: <msg>@ and
larch exits with status 101 (like cargo).
-}
newtype LarchError = LarchError String

instance Show LarchError where
    show (LarchError m) = m

instance Exception LarchError

throwLarch :: String -> IO a
throwLarch = throwIO . LarchError

colorEnabled :: IO Bool
colorEnabled = do
    noColor <- lookupEnv "NO_COLOR"
    force <- lookupEnv "LARCH_COLOR"
    tty <- hIsTerminalDevice stderr
    pure $ case force of
        Just "always" -> True
        Just "never" -> False
        _ -> tty && maybe True null noColor

paint :: String -> String -> IO String
paint code s = do
    c <- colorEnabled
    pure (if c then "\ESC[" ++ code ++ "m" ++ s ++ "\ESC[0m" else s)

pad :: String -> String
pad w = replicate (12 - length w) ' ' ++ w

-- | @status "Compiling" "foo v0.1.0"@ prints @   Compiling foo v0.1.0@.
status :: String -> String -> IO ()
status verb msg = do
    v <- paint "1;32" (pad verb)
    hPutStrLn stderr (v ++ " " ++ msg)

statusCyan :: String -> String -> IO ()
statusCyan verb msg = do
    v <- paint "1;36" (pad verb)
    hPutStrLn stderr (v ++ " " ++ msg)

warn :: String -> IO ()
warn msg = do
    p <- paint "1;33" "warning"
    hPutStrLn stderr (p ++ ": " ++ msg)

note :: String -> IO ()
note msg = do
    p <- paint "1;36" "note"
    hPutStrLn stderr (p ++ ": " ++ msg)

errorMsg :: String -> IO ()
errorMsg msg = do
    p <- paint "1;31" "error"
    hPutStrLn stderr (p ++ ": " ++ msg)
