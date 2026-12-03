{- | Where larch keeps things. Everything lives under @$LARCH_HOME@
(default @~/.larch@), mirroring rustup/cargo:

> ~/.larch/
>   bin/          larch itself + proxies (ghc, ghci, ghc-pkg, larch-analyzer, ...)
>   toolchains/   ghc-9.12.4-x86_64-linux/ ...
>   downloads/    verified tarball cache
>   tmp/          scratch space for installs (same filesystem => atomic renames)
>   settings.toml default toolchain + directory overrides
-}
module Larch.Paths (
    larchHome,
    binDir,
    toolchainsDir,
    downloadsDir,
    tmpDir,
    settingsFile,
    findUpwards,
) where

import System.Directory
import System.Environment (lookupEnv)
import System.FilePath

larchHome :: IO FilePath
larchHome = do
    env <- lookupEnv "LARCH_HOME"
    case env of
        Just p | not (null p) -> makeAbsolute p
        _ -> (</> ".larch") <$> getHomeDirectory

binDir, toolchainsDir, downloadsDir, tmpDir, settingsFile :: IO FilePath
binDir = (</> "bin") <$> larchHome
toolchainsDir = (</> "toolchains") <$> larchHome
downloadsDir = (</> "downloads") <$> larchHome
tmpDir = (</> "tmp") <$> larchHome
settingsFile = (</> "settings.toml") <$> larchHome

{- | Search @dir@ and its ancestors for a file called @name@; returns the
directory that contains it.
-}
findUpwards :: String -> FilePath -> IO (Maybe FilePath)
findUpwards name start = makeAbsolute start >>= go
  where
    go dir = do
        found <- doesFileExist (dir </> name)
        if found
            then pure (Just dir)
            else
                let parent = takeDirectory dir
                 in if parent == dir then pure Nothing else go parent
