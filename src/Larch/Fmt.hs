{- | @larch fmt@: fourmolu, managed by larch like a toolchain component.

Formatting is not tied to a GHC version (fourmolu bundles its own parser), so
the formatter is a global tool: @~/.larch/tools/fourmolu-<ver>/fourmolu@,
installed on first use from a pinned, sha256-verified release.
Style is configured with fourmolu's own @fourmolu.yaml@ (searched upwards).
-}
module Larch.Fmt (
    fmtCmd,
) where

import Control.Monad
import Data.List (sort)
import Larch.Manifest
import Larch.Paths (larchHome)
import Larch.Process
import Larch.Term
import Larch.Toolchain (Artifact (..), activeToolchain, currentPlatform, fetchArtifact, toolEnv, withScratch)
import Larch.Zip
import System.Directory
import System.Exit
import System.FilePath

fourmoluVersion :: String
fourmoluVersion = "0.21.0.0"

fourmoluDist :: [(String, Artifact)]
fourmoluDist =
    [
        ( "x86_64-linux"
        , Artifact
            ( "https://github.com/fourmolu/fourmolu/releases/download/v"
                ++ fourmoluVersion
                ++ "/fourmolu-"
                ++ fourmoluVersion
                ++ "-linux-x86_64.zip"
            )
            "aadf6931653df7b96f52014cf8eb4285a3e8778cd0b531499fc3ee013e1e00c7"
        )
    ]

fourmoluExe :: IO FilePath
fourmoluExe = do
    home <- larchHome
    let dir = home </> "tools" </> ("fourmolu-" ++ fourmoluVersion)
        exe = dir </> "fourmolu"
    ok <- doesFileExist exe
    unless ok $ do
        plat <- either throwLarch pure currentPlatform
        art <- maybe (throwLarch ("no fourmolu build for " ++ plat)) pure (lookup plat fourmoluDist)
        zipFile <- fetchArtifact ("fourmolu " ++ fourmoluVersion) art
        withScratch "fourmolu" $ \work -> do
            status "Installing" ("fourmolu " ++ fourmoluVersion)
            let tmp = work </> "fourmolu"
            extractMember zipFile "/fourmolu" tmp
            p <- getPermissions tmp
            setPermissions tmp (setOwnerExecutable True p)
            createDirectoryIfMissing True dir
            renameFile tmp exe
    pure exe

-- | @fmtCmd check extraArgs@
fmtCmd :: Bool -> [String] -> IO ()
fmtCmd check extra = do
    root <- getCurrentDirectory >>= findProjectRoot
    m <- loadManifest root
    exe <- fourmoluExe
    -- fourmolu's release binary links gmp dynamically; the toolchain vendors it
    tc <- activeToolchain Nothing root
    env <- toolEnv tc
    files <- fmap concat . forM ["src", "tests"] $ \d -> do
        e <- doesDirectoryExist (root </> d)
        if e then hsFiles (root </> d) else pure []
    hasScript <- doesFileExist (root </> "Build.hs")
    let targets = files ++ [root </> "Build.hs" | hasScript]
        exts = ("-X" ++ mEdition m) : map ("-X" ++) (mExtensions m)
        args =
            ["--mode", if check then "check" else "inplace", "--quiet"]
                ++ concat [["-o", x] | x <- exts]
                ++ extra
                ++ targets
    unless (null targets) $ do
        ec <- runCode (Just env) exe args
        case ec of
            ExitSuccess -> pure ()
            ExitFailure _
                | check -> do
                    errorMsg "some files are not formatted; run `larch fmt` to fix them"
                    exitWith (ExitFailure 1)
                | otherwise -> exitWith (ExitFailure 101)

hsFiles :: FilePath -> IO [FilePath]
hsFiles dir = do
    es <- sort <$> listDirectory dir
    fmap concat . forM [e | e <- es, take 1 e /= "."] $ \e -> do
        let p = dir </> e
        isDir <- doesDirectoryExist p
        if isDir then hsFiles p else pure [p | takeExtension e == ".hs"]
