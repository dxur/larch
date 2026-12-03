{- | rustup-style proxies. @~/.larch/bin/ghc@ etc. are symlinks to the larch
binary; larch looks at the name it was invoked as and forwards to the
active toolchain's real program.
-}
module Larch.Proxy (
    proxyNames,
    runProxy,
    selfInstall,
) where

import Control.Monad
import Data.List (isPrefixOf)
import Larch.Paths
import Larch.Process
import Larch.Term
import Larch.Toolchain
import System.Directory
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath

proxyNames :: [String]
proxyNames = ["ghc", "ghci", "ghc-pkg", "haddock", "hsc2hs", "runghc", "runhaskell", "hpc", "hp2ps"]

-- | Mirrors the wrapper scripts GHC's `make install` would have generated.
runProxy :: String -> [String] -> IO ()
runProxy name args0 = do
    let (plus, args) = case args0 of
            ('+' : v) : rest -> (Just v, rest)
            _ -> (Nothing, args0)
    cwd <- getCurrentDirectory
    tc <- activeToolchain plus cwd
    env <- toolEnv tc
    let lib = tcLibDir tc
        exe = tcExe tc
        go e as = execReplace (Just env) e as
    case name of
        "ghc" -> go (exe "ghc") (("-B" ++ lib) : args)
        "ghci" -> go (exe "ghc") ("--interactive" : ("-B" ++ lib) : args)
        "ghc-pkg" -> go (exe "ghc-pkg") (["--global-package-db", lib </> "package.conf.d"] ++ args)
        "haddock" -> go (exe "haddock") (("-B" ++ lib) : ("-l" ++ lib) : args)
        "runghc" -> go (exe "runghc") (["-f", exe "ghc"] ++ args)
        "runhaskell" -> go (exe "runghc") (["-f", exe "ghc"] ++ args)
        "hsc2hs" -> do
            tmpl <- findFile' lib "template-hsc.h"
            go (exe "hsc2hs") (maybe [] (\t -> ["--template=" ++ t]) tmpl ++ args)
        _ -> go (exe name) args
  where
    findFile' dir f = do
        let p = dir </> f
        e <- doesFileExist p
        pure (if e then Just p else Nothing)

-- | Install the running binary as ~/.larch/bin/larch and (re)create proxies.
selfInstall :: IO ()
selfInstall = do
    bin <- binDir
    createDirectoryIfMissing True bin
    self <- getExecutablePath >>= canonicalizePath
    let dest = bin </> "larch"
    destExists <- doesFileExist dest
    same <- if destExists then (== self) <$> canonicalizePath dest else pure False
    unless same $ do
        copyFile self (dest ++ ".tmp")
        renameFile (dest ++ ".tmp") dest
    forM_ ("larch-analyzer" : proxyNames) $ \n -> do
        let link = bin </> n
        removePathForcibly link
        createFileLink "larch" link
    status "Installed" ("larch to " ++ dest)
    status "Linked" (unwords ("larch-analyzer" : proxyNames))
    path <- maybe "" id <$> lookupEnv "PATH"
    let onPath = any (\p -> dropTrailingPathSeparator p == bin) (splitSearchPath path)
    unless onPath $ do
        note (bin ++ " is not in your PATH")
        shell <- maybe "" id <$> lookupEnv "SHELL"
        let hint
                | "fish" `isSuffixOf'` shell = "fish_add_path " ++ bin
                | otherwise = "export PATH=\"" ++ bin ++ ":$PATH\"   # add to ~/.bashrc or ~/.zshrc"
        note ("add it with:  " ++ hint)
  where
    isSuffixOf' suf s = reverse suf `isPrefixOf` reverse s
