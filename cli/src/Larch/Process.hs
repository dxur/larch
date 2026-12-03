-- | Running external programs.
module Larch.Process (
    Env,
    runCode,
    runCodeIn,
    runOrFail,
    runOrFailIn,
    readOrFail,
    execReplace,
    findExe,
    requireExe,
    modifyEnv,
    prependPath,
) where

import Data.List (intercalate)
import Larch.Term
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.Exit
import System.Posix.Process (executeFile)
import System.Process

-- | A full environment for a child process.
type Env = [(String, String)]

-- | Run a program with inherited stdio, returning its exit code.
runCode :: Maybe Env -> FilePath -> [String] -> IO ExitCode
runCode env exe args = do
    (_, _, _, ph) <- createProcess (proc exe args){env = env, delegate_ctlc = True}
    waitForProcess ph

-- | 'runCode' in a working directory.
runCodeIn :: Maybe FilePath -> Maybe Env -> FilePath -> [String] -> IO ExitCode
runCodeIn dir env exe args = do
    (_, _, _, ph) <- createProcess (proc exe args){env = env, cwd = dir, delegate_ctlc = True}
    waitForProcess ph

runOrFail :: Maybe Env -> FilePath -> [String] -> IO ()
runOrFail = runOrFailIn Nothing

-- | Like 'runOrFail' with an optional working directory.
runOrFailIn :: Maybe FilePath -> Maybe Env -> FilePath -> [String] -> IO ()
runOrFailIn dir env exe args = do
    (_, _, _, ph) <- createProcess (proc exe args){env = env, cwd = dir, delegate_ctlc = True}
    ec <- waitForProcess ph
    case ec of
        ExitSuccess -> pure ()
        ExitFailure n ->
            throwLarch ("command failed with exit code " ++ show n ++ ":\n  " ++ unwords (exe : args))

-- | Run a program and capture stdout; throws (with stderr) on failure.
readOrFail :: Maybe Env -> FilePath -> [String] -> IO String
readOrFail env exe args = do
    (ec, out, err) <- readCreateProcessWithExitCode (proc exe args){env = env} ""
    case ec of
        ExitSuccess -> pure out
        ExitFailure n ->
            throwLarch $
                "command failed with exit code "
                    ++ show n
                    ++ ":\n  "
                    ++ unwords (exe : args)
                    ++ (if null err then "" else "\n" ++ err)

-- | Replace the current process (proxies, `larch run`), like rustup does on unix.
execReplace :: Maybe Env -> FilePath -> [String] -> IO a
execReplace env exe args = executeFile exe False args env

findExe :: String -> IO (Maybe FilePath)
findExe = findExecutable

requireExe :: String -> String -> IO FilePath
requireExe name why = do
    r <- findExecutable name
    case r of
        Just p -> pure p
        Nothing -> throwLarch ("`" ++ name ++ "` not found in PATH (needed to " ++ why ++ ")")

-- | Current environment with some variables overridden.
modifyEnv :: [(String, Maybe String -> String)] -> IO Env
modifyEnv mods = do
    env <- getEnvironment
    let keys = map fst mods
        untouched = filter ((`notElem` keys) . fst) env
        changed = [(k, f (lookup k env)) | (k, f) <- mods]
    pure (changed ++ untouched)

-- | Helper for PATH-like variables.
prependPath :: [FilePath] -> Maybe String -> String
prependPath dirs old = intercalate ":" (dirs ++ maybe [] (filter (not . null) . pure) old)
