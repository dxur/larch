{-# LANGUAGE LambdaCase #-}

{- | rustup, for GHC.

A toolchain is a self-contained directory under @~/.larch/toolchains/@:

> ghc-9.12.4-x86_64-linux/
>   bin/ lib/ ...        the official GHC bindist, used in place (relocatable)
>   larch-sys/lib/       vendored libgmp.so.10 + libtinfo.so.6 (runtime of ghc itself)
>   larch-sys/static/    libgmp.a, so binaries larch builds only need glibc
>   hls/                 optional HLS component (bin/ + lib/<ghc>/)

Like rustup, the only host requirements are glibc and a C toolchain (cc/ld/ar).
Proxies set LD_LIBRARY_PATH to the toolchain's own libraries, as rustup does.

Which toolchain is active, highest priority first:
  1. @+<version>@ on the command line (sets LARCH_TOOLCHAIN)
  2. @LARCH_TOOLCHAIN@
  3. @larch-toolchain.toml@ in the current directory or a parent
  4. a directory override (@larch toolchain override set@)
  5. the default toolchain
-}
module Larch.Toolchain (
    Toolchain (..),
    tcExe,
    tcLibDir,
    tcSysLibDir,
    tcStaticDir,
    currentPlatform,
    Artifact (..),
    fetchArtifact,
    withScratch,
    toolchainName,
    resolveVersion,
    channels,
    availableVersions,
    installToolchain,
    uninstallToolchain,
    installedToolchains,
    Source (..),
    describeSource,
    resolveActive,
    activeToolchain,
    toolEnv,
    ghcInfo,

    -- * Settings
    Settings (..),
    loadSettings,
    saveSettings,

    -- * Components
    hlsVersion,
    hlsExe,
    hlsInstalled,
    hlsEnv,
    installHls,
) where

import Control.Exception (onException)
import Control.Monad
import Data.Char (isSpace)
import Data.List (isPrefixOf, sortOn, stripPrefix)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Ord (Down (..))
import Larch.Paths
import Larch.Process
import Larch.Term
import Larch.Toml
import Larch.Version (parseVersion)
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath
import System.Info qualified as Info
import System.Posix.Process (getProcessID)

data Toolchain = Toolchain
    { tcName :: String
    -- ^ e.g. @ghc-9.12.4-x86_64-linux@
    , tcVersion :: String
    -- ^ e.g. @9.12.4@
    , tcDir :: FilePath
    }

tcExe :: Toolchain -> String -> FilePath
tcExe tc n = tcDir tc </> "bin" </> n

tcLibDir, tcSysLibDir, tcStaticDir :: Toolchain -> FilePath
tcLibDir tc = tcDir tc </> "lib"
tcSysLibDir tc = tcDir tc </> "larch-sys" </> "lib"
tcStaticDir tc = tcDir tc </> "larch-sys" </> "static"

------------------------------------------------------------------------------
-- Distribution manifest
--
-- Built in for now; later this moves to a signed manifest served by the larch
-- dist server (like static.rust-lang.org/dist/channel-*.toml).

data Artifact = Artifact
    { artUrl :: String
    , artSha256 :: String
    }

currentPlatform :: Either String String
currentPlatform = case (Info.arch, Info.os) of
    ("x86_64", "linux") -> Right "x86_64-linux"
    (a, o) -> Left ("larch does not support toolchains for `" ++ a ++ "-" ++ o ++ "` yet")

toolchainName :: String -> String -> String
toolchainName ver plat = "ghc-" ++ ver ++ "-" ++ plat

ghcDist :: [(String, [(String, Artifact)])]
ghcDist =
    [ ("9.14.1", [("x86_64-linux", deb12 "9.14.1" "60f7ab75f28df892729fbaff3a54f58ee3ad7e731929f1b2f3eb0208f73de841")])
    , ("9.12.4", [("x86_64-linux", deb12 "9.12.4" "cdc60a66f1c89604975c896b3c7577b079b602d8fb093af0f4b2b0912fa47bd1")])
    , ("9.10.3", [("x86_64-linux", deb12 "9.10.3" "1ac63f04eac0ad551d45cbde38f27e0e3f43ceefd98833fae1fa3f2dbd042367")])
    ]
  where
    deb12 v = Artifact ("https://downloads.haskell.org/~ghc/" ++ v ++ "/ghc-" ++ v ++ "-x86_64-deb12-linux.tar.xz")

-- | Named channels, like rustup's stable/beta/nightly.
channels :: [(String, String)]
channels = [("recommended", "9.12.4"), ("latest", "9.14.1")]

availableVersions :: [String]
availableVersions = map fst ghcDist

{- | System libraries GHC bindists link against that we vendor (Debian 12 builds,
matching the deb12 GHC bindists).
-}
sysDist :: [(String, [Artifact])]
sysDist =
    [
        ( "x86_64-linux"
        ,
            [ Artifact (debPool ++ "g/gmp/libgmp10_6.2.1+dfsg1-1.1_amd64.deb") "187aedef2ed763f425c1e523753b9719677633c7eede660401739e9c893482bd"
            , Artifact (debPool ++ "g/gmp/libgmp-dev_6.2.1+dfsg1-1.1_amd64.deb") "a12b9dd1bf84dd3357c2aee2cb9c10092ebccff0c879648566ae87d27ba7ecc0"
            , Artifact (debPool ++ "n/ncurses/libtinfo6_6.4-4_amd64.deb") "072d908f38f51090ca28ca5afa3b46b2957dc61fe35094c0b851426859a49a51"
            ]
        )
    ]
  where
    debPool = "https://deb.debian.org/debian/pool/main/"

hlsVersion :: String
hlsVersion = "2.15.0.0"

hlsDist :: [(String, Artifact)]
hlsDist =
    [
        ( "x86_64-linux"
        , Artifact
            ( "https://downloads.haskell.org/~hls/haskell-language-server-"
                ++ hlsVersion
                ++ "/haskell-language-server-"
                ++ hlsVersion
                ++ "-x86_64-linux-deb12.tar.xz"
            )
            "d0f42ebb41769dac09e6568d93c96c4be952572f06a78c62a68f12b1ffcdb8b5"
        )
    ]

hlsSupportedGhcs :: [String]
hlsSupportedGhcs = ["9.6.7", "9.8.4", "9.10.3", "9.12.2", "9.12.4", "9.14.1"]

-- | Accepts @9.12.4@, @ghc-9.12.4@, @ghc-9.12.4-x86_64-linux@, or a channel name.
resolveVersion :: String -> Either String String
resolveVersion spec
    | Just v <- lookup spec channels = Right v
    | otherwise =
        let s1 = fromMaybe spec (stripPrefix "ghc-" spec)
            s2 = either (const s1) (\p -> fromMaybe s1 (stripSuffix ("-" ++ p) s1)) currentPlatform
         in if isJust (parseVersion s2)
                then Right s2
                else Left ("invalid toolchain name `" ++ spec ++ "`")
  where
    stripSuffix suf s = reverse <$> stripPrefix (reverse suf) (reverse s)

------------------------------------------------------------------------------
-- Downloads

fetchArtifact :: String -> Artifact -> IO FilePath
fetchArtifact label art = do
    dl <- downloadsDir
    createDirectoryIfMissing True dl
    let file = dl </> takeFileName (artUrl art)
    exists <- doesFileExist file
    cached <- if exists then (== artSha256 art) <$> sha256File file else pure False
    unless cached $ do
        status "Downloading" label
        curl <- requireExe "curl" "download toolchains"
        let part = file ++ ".part"
        runOrFail Nothing curl ["-fL", "--retry", "3", "--progress-bar", "-o", part, artUrl art]
        h <- sha256File part
        when (h /= artSha256 art) $ do
            removeFile part
            throwLarch $
                "checksum mismatch for "
                    ++ artUrl art
                    ++ "\n  expected: "
                    ++ artSha256 art
                    ++ "\n  actual:   "
                    ++ h
        renameFile part file
    pure file

sha256File :: FilePath -> IO String
sha256File f = do
    m <- findExe "sha256sum"
    out <- case m of
        Just e -> readOrFail Nothing e [f]
        Nothing -> do
            s <- requireExe "shasum" "verify downloads"
            readOrFail Nothing s ["-a", "256", f]
    pure (takeWhile (not . isSpace) out)

{- | A fresh scratch directory under ~/.larch/tmp (same filesystem as the
final location, so installing is an atomic rename).
-}
withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch label act = do
    base <- tmpDir
    pid <- getProcessID
    let dir = base </> (label ++ "-" ++ show pid)
    exists <- doesDirectoryExist dir
    when exists (removeDirectoryRecursive dir)
    createDirectoryIfMissing True dir
    r <- act dir `onException` removePathForcibly dir
    removePathForcibly dir
    pure r

------------------------------------------------------------------------------
-- Install / uninstall

installedToolchains :: IO [Toolchain]
installedToolchains = do
    dir <- toolchainsDir
    exists <- doesDirectoryExist dir
    names <- if exists then listDirectory dir else pure []
    plat <- either (const (pure "")) pure currentPlatform
    let parse n = do
            rest <- stripPrefix "ghc-" n
            let ver = takeWhile (/= '-') rest
            guard (n == toolchainName ver plat)
            pure (Toolchain n ver (dir </> n))
    pure (sortOn (Down . parseVersion . tcVersion) (mapMaybe parse names))

findInstalled :: String -> IO (Maybe Toolchain)
findInstalled ver = do
    plat <- either throwLarch pure currentPlatform
    dir <- toolchainsDir
    let name = toolchainName ver plat
        tc = Toolchain name ver (dir </> name)
    ok <- doesFileExist (tcExe tc "ghc")
    pure (if ok then Just tc else Nothing)

installToolchain :: String -> IO Toolchain
installToolchain spec = do
    ver <- either throwLarch pure (resolveVersion spec)
    plat <- either throwLarch pure currentPlatform
    existing <- findInstalled ver
    case existing of
        Just tc -> do
            status "Unchanged" (tcName tc ++ " is already installed")
            pure tc
        Nothing -> do
            art <-
                maybe
                    (throwLarch ("toolchain `" ++ spec ++ "` is not available\n\nhelp: available versions: " ++ unwords availableVersions))
                    pure
                    (lookup ver ghcDist >>= lookup plat)
            let name = toolchainName ver plat
            tarball <- fetchArtifact ("ghc " ++ ver ++ " (" ++ plat ++ ")") art
            debs <- forM (fromMaybe [] (lookup plat sysDist)) $ \a ->
                fetchArtifact (takeFileName (artUrl a)) a
            dest <- (</> name) <$> toolchainsDir
            withScratch ("install-" ++ name) $ \work -> do
                status "Installing" name
                tar <- requireExe "tar" "unpack toolchains"
                createDirectoryIfMissing True (work </> "ghc")
                runOrFail Nothing tar ["-xJf", tarball, "-C", work </> "ghc"]
                tops <- listDirectory (work </> "ghc")
                stage <- case tops of
                    [t] -> pure (work </> "ghc" </> t)
                    _ -> throwLarch ("unexpected layout in " ++ tarball)
                vendorSysLibs work stage debs
                patchSettings (stage </> "lib" </> "settings")
                forM_ ["configure", "Makefile", "mk", "config.guess", "config.sub", "config.mk.in", "install-sh", "build.mk", "default.host.target.in", "default.target.in", "wrappers", "INSTALL"] $ \f ->
                    removePathForcibly (stage </> f)
                createDirectoryIfMissing True (takeDirectory dest)
                removePathForcibly dest
                renameDirectory stage dest
            let tc = Toolchain name ver dest
            env <- toolEnv tc
            runOrFail (Just env) (tcExe tc "ghc-pkg") ["--global-package-db", tcLibDir tc </> "package.conf.d", "recache"]
            got <- filter (not . isSpace) <$> readOrFail (Just env) (tcExe tc "ghc") ["--numeric-version"]
            when (got /= ver) $ throwLarch ("installed toolchain reports version " ++ got ++ ", expected " ++ ver)
            s <- loadSettings
            when (sDefault s == Nothing) $ do
                saveSettings s{sDefault = Just ver}
                status "Default" ("toolchain set to " ++ name)
            status "Installed" name
            pure tc

-- | Unpack the vendored .debs and keep only the libraries we need.
vendorSysLibs :: FilePath -> FilePath -> [FilePath] -> IO ()
vendorSysLibs _ _ [] = pure ()
vendorSysLibs work stage debs = do
    ar <- requireExe "ar" "unpack vendored system libraries (install binutils)"
    tar <- requireExe "tar" "unpack toolchains"
    let sysroot = work </> "sysroot"
        libDir = stage </> "larch-sys" </> "lib"
        staticDir = stage </> "larch-sys" </> "static"
    createDirectoryIfMissing True sysroot
    forM_ (zip [0 :: Int ..] debs) $ \(i, deb) -> do
        let x = work </> ("deb" ++ show i)
        createDirectoryIfMissing True x
        runOrFailIn (Just x) Nothing ar ["x", deb]
        members <- listDirectory x
        case filter ("data.tar" `isPrefixOf`) members of
            [d] -> runOrFail Nothing tar ["-xf", x </> d, "-C", sysroot]
            _ -> throwLarch ("unexpected .deb layout: " ++ deb)
    createDirectoryIfMissing True libDir
    createDirectoryIfMissing True staticDir
    forM_ [sysroot </> "usr/lib/x86_64-linux-gnu", sysroot </> "lib/x86_64-linux-gnu"] $ \d -> do
        exists <- doesDirectoryExist d
        files <- if exists then listDirectory d else pure []
        forM_ files $ \f -> do
            when (any (`isPrefixOf` f) ["libgmp.so.10", "libtinfo.so.6"]) $
                copyFile (d </> f) (libDir </> f)
            when (f == "libgmp.a") $
                copyFile (d </> f) (staticDir </> f)
    -- GHCi dlopen()s the unversioned name
    createFileLink "libgmp.so.10" (libDir </> "libgmp.so")
    -- link-time name for programs that use terminfo (haskeline, ghci-like tools)
    createFileLink ("../lib" </> "libtinfo.so.6") (staticDir </> "libtinfo.so")

{- | Make the bindist's default settings work without `configure && make install`:
use the C compiler's default linker instead of the deprecated gold.
-}
patchSettings :: FilePath -> IO ()
patchSettings f = do
    s <- readFile f
    length s `seq` pure ()
    case reads s :: [([(String, String)], String)] of
        [(kvs, rest)] | all isSpace rest -> writeFile f (show (map fix kvs) ++ "\n")
        _ -> warn ("could not parse " ++ f ++ "; leaving it unchanged")
  where
    fix (k@"C compiler link flags", v) = (k, unwords (filter (/= "-fuse-ld=gold") (words v)))
    fix (k@"Merge objects command", "ld.gold") = (k, "ld")
    fix kv = kv

uninstallToolchain :: String -> IO ()
uninstallToolchain spec = do
    ver <- either throwLarch pure (resolveVersion spec)
    m <- findInstalled ver
    case m of
        Nothing -> throwLarch ("toolchain `" ++ spec ++ "` is not installed")
        Just tc -> do
            status "Removing" (tcName tc)
            removeDirectoryRecursive (tcDir tc)
            s <- loadSettings
            when (sDefault s == Just ver) $ do
                saveSettings s{sDefault = Nothing}
                warn "the default toolchain was uninstalled; set a new one with `larch toolchain default <version>`"
            status "Uninstalled" (tcName tc)

------------------------------------------------------------------------------
-- Settings (~/.larch/settings.toml)

data Settings = Settings
    { sDefault :: Maybe String
    , sOverrides :: [(FilePath, String)]
    }

loadSettings :: IO Settings
loadSettings = do
    f <- settingsFile
    exists <- doesFileExist f
    if not exists
        then pure (Settings Nothing [])
        else do
            src <- readFile f
            length src `seq` pure ()
            case parseToml f src of
                Left e -> throwLarch ("could not parse " ++ f ++ ":\n" ++ e)
                Right t -> do
                    let def = case M.lookup "default-toolchain" t of
                            Just (VString v) -> Just v
                            _ -> Nothing
                        ovs = case M.lookup "overrides" t of
                            Just (VTable o) -> [(k, v) | (k, VString v) <- M.toList o]
                            _ -> []
                    pure (Settings def ovs)

saveSettings :: Settings -> IO ()
saveSettings s = do
    f <- settingsFile
    createDirectoryIfMissing True (takeDirectory f)
    let body =
            unlines $
                ["# larch settings; managed by `larch toolchain`."]
                    ++ maybe [] (\d -> ["default-toolchain = " ++ renderString d]) (sDefault s)
                    ++ ["", "[overrides]"]
                    ++ [renderString k ++ " = " ++ renderString v | (k, v) <- sOverrides s]
    writeFile (f ++ ".tmp") body
    renameFile (f ++ ".tmp") f

------------------------------------------------------------------------------
-- Active toolchain

data Source
    = FromArg
    | FromEnv
    | FromFile FilePath
    | FromOverride FilePath
    | FromDefault

describeSource :: Source -> String
describeSource = \case
    FromArg -> "overridden by +toolchain on the command line"
    FromEnv -> "overridden by environment variable LARCH_TOOLCHAIN"
    FromFile f -> "overridden by '" ++ f ++ "'"
    FromOverride d -> "directory override for '" ++ d ++ "'"
    FromDefault -> "default"

toolchainFileName :: FilePath
toolchainFileName = "larch-toolchain.toml"

-- | Returns (version, why, components requested by a toolchain file).
resolveActive :: Maybe String -> FilePath -> IO (String, Source, [String])
resolveActive plus cwd = do
    env <- lookupEnv "LARCH_TOOLCHAIN"
    fileDir <- findUpwards toolchainFileName cwd
    settings <- loadSettings
    absCwd <- makeAbsolute cwd
    let override =
            sortOn
                (Down . length . fst)
                [(d, v) | (d, v) <- sOverrides settings, d == absCwd || addTrailingPathSeparator d `isPrefixOf` absCwd]
        ver = either throwLarch pure . resolveVersion
    case (plus, env, fileDir, override, sDefault settings) of
        (Just p, _, _, _, _) -> ver p >>= \v -> pure (v, FromArg, [])
        (_, Just e, _, _, _) | not (null e) -> ver e >>= \v -> pure (v, FromEnv, [])
        (_, _, Just d, _, _) -> do
            let f = d </> toolchainFileName
            (spec, comps) <- readToolchainFile f
            v <- ver spec
            pure (v, FromFile f, comps)
        (_, _, _, (d, o) : _, _) -> ver o >>= \v -> pure (v, FromOverride d, [])
        (_, _, _, _, Just def) -> ver def >>= \v -> pure (v, FromDefault, [])
        _ ->
            throwLarch
                "no default toolchain is configured\n\nhelp: run `larch toolchain install recommended`"

readToolchainFile :: FilePath -> IO (String, [String])
readToolchainFile f = do
    src <- readFile f
    length src `seq` pure ()
    let bad :: String -> IO a
        bad e = throwLarch ("invalid " ++ f ++ ": " ++ e)
    case parseToml f src of
        Left e -> bad ('\n' : e)
        Right t -> case M.lookup "toolchain" t of
            Just (VTable tc) -> do
                ghc <- case M.lookup "ghc" tc of
                    Just (VString v) -> pure v
                    _ -> bad "expected `ghc = \"<version>\"` under `[toolchain]`"
                comps <- case M.lookup "components" tc of
                    Nothing -> pure []
                    Just (VArray vs) -> pure [c | VString c <- vs]
                    Just _ -> bad "`components` must be an array of strings"
                pure (ghc, comps)
            _ -> bad "missing `[toolchain]` table"

{- | The toolchain to use from @cwd@, installing it if it was explicitly
requested (by a toolchain file, +arg or env) but is missing, like rustup.
-}
activeToolchain :: Maybe String -> FilePath -> IO Toolchain
activeToolchain plus cwd = do
    (ver, src, comps) <- resolveActive plus cwd
    m <- findInstalled ver
    tc <- case (m, src) of
        (Just tc, _) -> pure tc
        (Nothing, FromDefault) -> do
            plat <- either throwLarch pure currentPlatform
            throwLarch
                ( "the default toolchain `"
                    ++ toolchainName ver plat
                    ++ "` is not installed"
                    ++ "\n\nhelp: run `larch toolchain install "
                    ++ ver
                    ++ "`"
                )
        (Nothing, _) -> do
            note ("installing toolchain `" ++ ver ++ "` (" ++ describeSource src ++ ")")
            installToolchain ver
    when ("hls" `elem` comps) $ do
        has <- hlsInstalled tc
        unless has (installHls tc)
    pure tc

{- | Environment for running toolchain programs. Like rustup, it also pins
LARCH_TOOLCHAIN so nested proxy calls (e.g. HLS -> ghc) agree.
-}
toolEnv :: Toolchain -> IO Env
toolEnv tc =
    modifyEnv
        [ ("LD_LIBRARY_PATH", prependPath [tcSysLibDir tc])
        , ("PATH", prependPath [tcDir tc </> "bin"])
        , ("LARCH_TOOLCHAIN", const (tcVersion tc))
        ]

-- | @ghc --info@ as an association list.
ghcInfo :: Toolchain -> IO [(String, String)]
ghcInfo tc = do
    env <- toolEnv tc
    out <- readOrFail (Just env) (tcExe tc "ghc") ["--info"]
    case reads out of
        [(kvs, _)] -> pure kvs
        _ -> throwLarch "could not parse `ghc --info` output"

------------------------------------------------------------------------------
-- HLS component

hlsDir :: Toolchain -> FilePath
hlsDir tc = tcDir tc </> "hls"

hlsExe :: Toolchain -> FilePath
hlsExe tc = hlsDir tc </> "bin" </> ("haskell-language-server-" ++ tcVersion tc)

hlsInstalled :: Toolchain -> IO Bool
hlsInstalled = doesFileExist . hlsExe

{- | HLS links against GHC's own shared libraries (like the upstream wrapper,
we put every subdirectory of the GHC libdir on LD_LIBRARY_PATH).
-}
hlsEnv :: Toolchain -> IO Env
hlsEnv tc = do
    let lib = tcLibDir tc
    entries <- listDirectory lib
    dirs <- filterM doesDirectoryExist (map (lib </>) entries)
    base <- toolEnv tc
    pure [(k, if k == "LD_LIBRARY_PATH" then prependPath dirs (Just v) else v) | (k, v) <- base]

installHls :: Toolchain -> IO ()
installHls tc = do
    plat <- either throwLarch pure currentPlatform
    unless (tcVersion tc `elem` hlsSupportedGhcs) $
        throwLarch ("HLS " ++ hlsVersion ++ " does not support ghc " ++ tcVersion tc)
    art <- maybe (throwLarch ("no HLS build for " ++ plat)) pure (lookup plat hlsDist)
    tarball <- fetchArtifact ("hls " ++ hlsVersion ++ " (" ++ plat ++ ")") art
    withScratch ("hls-" ++ tcName tc) $ \work -> do
        status "Installing" ("hls " ++ hlsVersion ++ " for " ++ tcName tc)
        tar <- requireExe "tar" "unpack components"
        let top = "haskell-language-server-" ++ hlsVersion
            exeMember = top </> "bin" </> ("haskell-language-server-" ++ tcVersion tc)
            libMember = top </> "lib" </> tcVersion tc
        runOrFail Nothing tar ["-xJf", tarball, "-C", work, exeMember, libMember]
        let dest = hlsDir tc
        removePathForcibly dest
        createDirectoryIfMissing True (dest </> "bin")
        createDirectoryIfMissing True (dest </> "lib")
        renameFile (work </> exeMember) (hlsExe tc)
        renameDirectory (work </> libMember) (dest </> "lib" </> tcVersion tc)
    status "Installed" ("hls " ++ hlsVersion ++ " for " ++ tcName tc)
