{- | Building packages by driving GHC directly (no Cabal, no Setup.hs).

Conventions (cargo-like, zero configuration):

> src/**/*.hs          library modules (all exposed), except:
> src/Main.hs          binary named after the package
> src/bin/foo.hs       binary `foo`
> src/bin/foo/Main.hs  binary `foo` with private modules in src/bin/foo/
> tests/*.hs           test suites (see "Larch.Test")
> Build.hs             build script, run before compiling the package

Packages with @compiler = "lhc"@ use the same layout but are compiled by lhc,
the larch Haskell compiler (see "Larch.Build" § lhc).

Output layout:

> target/debug/<bin>                         executables
> target/debug/build/<pkg>/{lib,bin/<bin>}   .o / .hi
> target/debug/build/<pkg>/{script,out,cbits}  build script, its output dir, C objects
> target/debug/package.db/                   every library, registered
> target/debug/.fingerprint/                 no-op build detection
-}
module Larch.Build (
    Profile (..),
    profileDir,

    -- * Commands
    buildCmd,
    checkCmd,
    runCmd,
    replCmd,
    cleanCmd,
    treeCmd,
    ideFlags,
    ideDeps,

    -- * Internals shared with test/doc
    Ctx (..),
    Unit (..),
    Layout (..),
    Bin (..),
    Native (..),
    mkCtx,
    cRoot,
    hasLib,
    buildDeps,
    buildLib,
    prepareNative,
    commonFlags,
    userFlags,
    optFlags,
    libModuleFiles,
    packageDb,
    srcDir,
    listHs,
    fileToModule,
    fingerprint,
    fresh,
    saveFingerprint,
    timed,
    ghc,
    supportDir,
) where

import Control.Applicative ((<|>))
import Control.Monad
import Data.Char (isAlphaNum, isAsciiUpper)
import Data.IORef
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, sort, stripPrefix)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import GHC.Clock (getMonotonicTime)
import Larch.Hash (shortHash)
import Larch.Manifest
import Larch.Paths (findUpwards)
import Larch.Process
import Larch.Resolve
import Larch.Support
import Larch.Term
import Larch.Toolchain
import Larch.Version
import Numeric (showFFloat)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit
import System.FilePath
import System.Process (cwd, env, proc, readCreateProcessWithExitCode)

data Profile = Dev | Release
    deriving (Eq)

profileDir :: Profile -> String
profileDir Dev = "debug"
profileDir Release = "release"

profileLabel :: Profile -> String
profileLabel Dev = "`dev` profile [unoptimized]"
profileLabel Release = "`release` profile [optimized]"

------------------------------------------------------------------------------
-- Targets

data Bin = Bin
    { binName :: String
    , binMain :: FilePath
    , binSrcDirs :: [FilePath]
    }

data Layout = Layout
    { lModules :: [String]
    , lBins :: [Bin]
    }

srcDir :: Manifest -> FilePath
srcDir m = mRoot m </> "src"

discoverLayout :: Manifest -> IO Layout
discoverLayout m = do
    let src = srcDir m
    hasSrc <- doesDirectoryExist src
    files <- if hasSrc then listHs src "" else pure []
    let libFiles = [f | f <- files, f /= "Main.hs", take 1 (splitDirectories f) /= ["bin"]]
    mods <- fmap concat . forM libFiles $ \f ->
        case fileToModule f of
            Just mo -> pure [mo]
            Nothing -> do
                warn ("ignoring `src" </> f ++ "`: not a valid module path (expected e.g. src/Data/Foo.hs)")
                pure []
    hasMain <- doesFileExist (src </> "Main.hs")
    let binDir = src </> "bin"
    hasBinDir <- doesDirectoryExist binDir
    entries <- if hasBinDir then sort <$> listDirectory binDir else pure []
    autoBins <- fmap concat . forM entries $ \e -> do
        isDir <- doesDirectoryExist (binDir </> e)
        if isDir
            then do
                ok <- doesFileExist (binDir </> e </> "Main.hs")
                pure [Bin e (binDir </> e </> "Main.hs") [binDir </> e] | ok]
            else pure [Bin (dropExtension e) (binDir </> e) [] | takeExtension e == ".hs"]
    let auto = [Bin (mName m) (src </> "Main.hs") [] | hasMain] ++ autoBins
        explicit = [Bin n (mRoot m </> p) [] | BinDecl n p <- mBins m]
        bins = explicit ++ [b | b <- auto, binName b `notElem` map binName explicit]
    hasScript <- doesFileExist (mRoot m </> "Build.hs")
    when (null mods && null bins && not hasScript) $
        throwLarch
            ( "no targets found in package `"
                ++ mName m
                ++ "`\n\n"
                ++ "help: add `src/Main.hs` for a binary, or modules under `src/` for a library"
            )
    pure (Layout mods bins)

-- | Recursively list .hs files, relative to the root.
listHs :: FilePath -> FilePath -> IO [FilePath]
listHs root rel = do
    entries <- sort <$> listDirectory (root </> rel)
    fmap concat . forM [e | e <- entries, take 1 e /= "."] $ \e -> do
        let r = if null rel then e else rel </> e
        isDir <- doesDirectoryExist (root </> r)
        if isDir
            then listHs root r
            else pure [r | takeExtension e == ".hs"]

fileToModule :: FilePath -> Maybe String
fileToModule f
    | all ok parts = Just (intercalate "." parts)
    | otherwise = Nothing
  where
    parts = splitDirectories (dropExtension f)
    ok (c : cs) = isAsciiUpper c && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
    ok [] = False

------------------------------------------------------------------------------
-- Build context: one unit per non-toolchain package in the graph

data Unit = Unit
    { uNode :: Node
    , uM :: Manifest
    , uLayout :: Layout
    , uUid :: String
    , uDepIds :: [String]
    -- ^ package ids of the direct dependencies (plus implicit base)
    , uDepUnits :: [String]
    -- ^ names of direct dependencies built by larch
    , uDevIds :: [String]
    -- ^ package ids of dev-dependencies (root only)
    , uLocal :: Bool
    -- ^ root or path package: show warnings
    , uAnnounced :: IORef Bool
    , uNative :: IORef (Maybe Native)
    }

-- | Results of the build script + native code of a unit.
data Native = Native
    { nvGhcOpts :: [String]
    , nvHsDirs :: [FilePath]
    -- ^ directories with generated Haskell modules (on the search path)
    , nvHsMods :: [String]
    -- ^ generated library modules
    , nvObjects :: [FilePath]
    -- ^ compiled C objects (archived into the library)
    , nvIncludeDirs :: [FilePath]
    , nvLibs :: [String]
    , nvLibDirs :: [FilePath]
    , nvInputs :: [FilePath]
    -- ^ files that should trigger a rebuild of the package
    }

data Ctx = Ctx
    { cTc :: Toolchain
    , cEnv :: Env
    , cProfile :: Profile
    , cTarget :: FilePath
    , cColor :: Bool
    , cGraph :: Graph
    , cUnits :: M.Map String Unit
    , cOrder :: [String]
    -- ^ dependencies first, root last (includes dev-dependencies)
    , cNormal :: [String]
    -- ^ units needed by a normal build (no dev-dependencies)
    }

cRoot :: Ctx -> Unit
cRoot ctx = cUnits ctx M.! nName (gRoot (cGraph ctx))

cM :: Ctx -> Manifest
cM = uM . cRoot

cLayout :: Ctx -> Layout
cLayout = uLayout . cRoot

mkCtx :: Profile -> IO Ctx
mkCtx prof = getCurrentDirectory >>= findProjectRoot >>= mkCtxAt prof UseLock

mkCtxAt :: Profile -> LockMode -> FilePath -> IO Ctx
mkCtxAt prof mode root = do
    m <- loadManifest root
    tc <- activeToolchain Nothing root
    env0 <- toolEnv tc
    g <- resolveGraph tc env0 m mode
    order <- topoOrder g
    color <- colorEnabled
    let baseId = [piId p | p <- gToolchain g, piName p == "base"]
        idOf d = case nSource d of
            SToolchain i -> i
            _ -> unitId d
    units <- fmap M.fromList . forM order $ \n -> do
        let node = gNodes g M.! n
        um <- maybe (throwLarch ("internal: no manifest for `" ++ n ++ "`")) pure (nManifest node)
        layout <- discoverLayout um
        hasScript <- doesFileExist (mRoot um </> "Build.hs")
        let isRoot = nSource node == SRoot
        unless (isRoot || hasScript || not (null (lModules layout))) $
            throwLarch ("package `" ++ n ++ "` has no library (no modules under `src/`), so it cannot be used as a dependency")
        let depNodes = [gNodes g M.! d | d <- nDeps node]
            ids = map idOf depNodes ++ (if "base" `elem` nDeps node then [] else baseId)
            devIds = map (idOf . (gNodes g M.!)) (nDevDeps node)
            local = case nSource node of SRoot -> True; SPath _ -> True; _ -> False
        ann <- newIORef False
        nat <- newIORef Nothing
        pure
            ( n
            , Unit node um layout (unitId node) ids [nName d | d <- depNodes, not (isToolchain (nSource d))] devIds local ann nat
            )
    target <- (</> profileDir prof) <$> targetDir root
    let db = target </> "package.db"
    hasCache <- doesFileExist (db </> "package.cache")
    unless hasCache $ do
        createDirectoryIfMissing True db
        runOrFail (Just env0) (tcExe tc "ghc-pkg") ["--package-db=" ++ db, "recache"]
    pure (Ctx tc env0 prof target color g units order (normalClosure g))

{- | Root/path packages are "inplace"; fetched packages get a source hash so a
source change (new commit) is a different unit.
-}
unitId :: Node -> String
unitId n = case nSource n of
    SGit{} -> base ++ "-" ++ take 8 (shortHash (show (nSource n)))
    SRegistry{} -> base ++ "-" ++ take 8 (shortHash (show (nSource n)))
    _ -> base ++ "-inplace"
  where
    base = nName n ++ "-" ++ showVersion (nVersion n)

{- | Packages built by larch, dependencies first. Detects cycles (possible
with path dependencies).
-}
topoOrder :: Graph -> IO [String]
topoOrder g = reverse . snd <$> visit [] ([], []) (nName (gRoot g))
  where
    visit stack (done, acc) n
        | n `elem` done = pure (done, acc)
        | n `elem` stack =
            throwLarch ("cyclic package dependency: " ++ intercalate " -> " (reverse (n : stack)))
        | otherwise = case M.lookup n (gNodes g) of
            Just node | not (isToolchain (nSource node)) -> do
                (done', acc') <- foldM (visit (n : stack)) (done, acc) (nDeps node ++ nDevDeps node)
                pure (n : done', n : acc')
            _ -> pure (done, acc)

normalClosure :: Graph -> [String]
normalClosure g = go [] [nName (gRoot g)]
  where
    go seen [] = seen
    go seen (n : rest)
        | n `elem` seen = go seen rest
        | otherwise = case M.lookup n (gNodes g) of
            Just node | not (isToolchain (nSource node)) -> go (n : seen) (nDeps node ++ rest)
            _ -> go seen rest

unitLabel :: Unit -> String
unitLabel u =
    nName (uNode u)
        ++ " v"
        ++ showVersion (nVersion (uNode u))
        ++ case nSource (uNode u) of
            SRoot -> " (" ++ mRoot (uM u) ++ ")"
            src -> sourceLabel src

pkgLabel :: Manifest -> String
pkgLabel m = mName m ++ " v" ++ showVersion (mVersion m) ++ " (" ++ mRoot m ++ ")"

hasLib :: Ctx -> Bool
hasLib = not . null . lModules . cLayout

packageDb :: Ctx -> FilePath
packageDb ctx = cTarget ctx </> "package.db"

unitBuildDir :: Ctx -> Unit -> FilePath
unitBuildDir ctx u = cTarget ctx </> "build" </> nName (uNode u)

libOut :: Ctx -> Unit -> FilePath
libOut ctx u = unitBuildDir ctx u </> "lib"

libArchive :: Ctx -> Unit -> FilePath
libArchive ctx u = libOut ctx u </> ("libHS" ++ uUid u ++ ".a")

-- | Generated support modules (Larch.BuildScript, Larch.Test) live here.
supportDir :: Ctx -> FilePath
supportDir ctx = cTarget ctx </> "larch-support"

{- | Flags shared by every GHC invocation for a unit.

@-fexternal-interpreter@: the bindist GHC is dynamically linked, so its
built-in interpreter (GHCi, Template Haskell) can only load shared
libraries. larch builds static libraries only; the external, statically
linked @ghc-iserv@ loads those directly with the RTS linker.
-}
commonFlags :: Ctx -> Unit -> [String]
commonFlags ctx u =
    ["-package-env=-", "-hide-all-packages", "-no-user-package-db", "-v0", "-fexternal-interpreter"]
        ++ ["-package-db", packageDb ctx]
        ++ ["-X" ++ mEdition m]
        ++ map ("-X" ++) (mExtensions m)
        ++ concat [["-package-id", i] | i <- uDepIds u]
        ++ ["-fdiagnostics-color=always" | cColor ctx]
  where
    m = uM u

-- | User ghc-options, with warnings silenced for fetched dependencies.
userFlags :: Unit -> [String]
userFlags u = mGhcOptions (uM u) ++ ["-w" | not (uLocal u)]

optFlags :: Profile -> [String]
optFlags Dev = ["-O0"]
optFlags Release = ["-O1"]

-- | Flags derived from the build script / native config, for compiling Haskell.
nativeFlags :: Native -> [String]
nativeFlags nv =
    map ("-i" ++) (nvHsDirs nv)
        ++ map ("-I" ++) (nvIncludeDirs nv)
        ++ nvGhcOpts nv

{- | Flags to link a package's native code directly (bins without a library,
ghci sessions).
-}
nativeLinkFlags :: Native -> [String]
nativeLinkFlags nv = nvObjects nv ++ map ("-L" ++) (nvLibDirs nv) ++ map ("-l" ++) (nvLibs nv)

announce :: Unit -> String -> IO ()
announce u verb = do
    done <- readIORef (uAnnounced u)
    unless done $ do
        writeIORef (uAnnounced u) True
        status verb (unitLabel u)

ghc :: Ctx -> Unit -> String -> [String] -> IO ()
ghc ctx u what flags = do
    ec <- runCode (Just (cEnv ctx)) (tcExe (cTc ctx) "ghc") flags
    case ec of
        ExitSuccess -> pure ()
        ExitFailure _ -> do
            errorMsg ("could not compile `" ++ nName (uNode u) ++ "` (" ++ what ++ ") due to previous error")
            exitWith (ExitFailure 101)

------------------------------------------------------------------------------
-- Fingerprints: skip GHC entirely when nothing changed.

fingerprint :: [FilePath] -> [String] -> IO String
fingerprint inputs flags = do
    stats <- forM (sort (nub inputs)) $ \f -> do
        exists <- doesFileExist f
        if exists
            then do
                t <- getModificationTime f
                s <- getFileSize f
                pure (f, show t, s)
            else pure (f, "missing", 0)
    pure (show (larchVersion, stats, flags))

fresh :: FilePath -> String -> [FilePath] -> IO Bool
fresh fpFile fp outputs = do
    outs <- and <$> mapM doesPathExist outputs
    exists <- doesFileExist fpFile
    if not (outs && exists)
        then pure False
        else do
            old <- readFile fpFile
            pure (length old `seq` old == fp)

saveFingerprint :: FilePath -> String -> IO ()
saveFingerprint f fp = do
    createDirectoryIfMissing True (takeDirectory f)
    writeFile f fp

allSourcesUnder :: [FilePath] -> IO [FilePath]
allSourcesUnder dirs = concat <$> mapM (\d -> map (d </>) <$> listHs d "") dirs

-- | Every file below a directory (or the file itself).
allFilesUnder :: FilePath -> IO [FilePath]
allFilesUnder p = do
    isDir <- doesDirectoryExist p
    if not isDir
        then pure [p]
        else do
            es <- sort <$> listDirectory p
            concat <$> mapM (allFilesUnder . (p </>)) [e | e <- es, take 1 e /= "."]

------------------------------------------------------------------------------
-- Build scripts (Build.hs) and native code

data Directives = Directives
    { dRerunFiles :: [FilePath]
    , dRerunEnv :: [String]
    , dGhcOpts :: [String]
    , dCSources :: [FilePath]
    , dIncludeDirs :: [FilePath]
    , dCcOpts :: [String]
    , dLibs :: [String]
    , dLibDirs :: [FilePath]
    , dWarnings :: [String]
    , dUnknown :: [String]
    }

parseDirectives :: FilePath -> String -> Directives
parseDirectives root out = foldr add (Directives [] [] [] [] [] [] [] [] [] []) (lines out)
  where
    abs' p = if isAbsolute p then p else root </> p
    add l d = case stripPrefix "larch:" l of
        Nothing -> d
        Just kv ->
            let (k, v0) = break (== '=') kv
                v = drop 1 v0
             in case k of
                    "rerun-if-changed" -> d{dRerunFiles = abs' v : dRerunFiles d}
                    "rerun-if-env-changed" -> d{dRerunEnv = v : dRerunEnv d}
                    "ghc-option" -> d{dGhcOpts = v : dGhcOpts d}
                    "c-source" -> d{dCSources = abs' v : dCSources d}
                    "include-dir" -> d{dIncludeDirs = abs' v : dIncludeDirs d}
                    "cc-option" -> d{dCcOpts = v : dCcOpts d}
                    "link-lib" -> d{dLibs = v : dLibs d}
                    "link-search" -> d{dLibDirs = abs' v : dLibDirs d}
                    "warning" -> d{dWarnings = v : dWarnings d}
                    _ -> d{dUnknown = k : dUnknown d}

-- | Compile and (if needed) run the package's Build.hs; returns its output.
runBuildScript :: Ctx -> Unit -> IO Directives
runBuildScript ctx u = do
    let m = uM u
        script = mRoot m </> "Build.hs"
        dir = unitBuildDir ctx u </> "script"
        exe = dir </> "build-script"
        outDir = unitBuildDir ctx u </> "out"
        outputFile = dir </> "output"
        runFpFile = dir </> "run-fingerprint"
        tc = cTc ctx
        tcPkgs = gToolchain (cGraph ctx)
    exists <- doesFileExist script
    if not exists
        then pure (parseDirectives (mRoot m) "")
        else do
            ids <- forM (["base", "directory", "filepath", "process"] ++ [depName d | d <- mBuildDeps m, depName d `notElem` ["base", "directory", "filepath", "process"]]) $ \n ->
                case [p | p <- tcPkgs, piName p == n] of
                    (p : _) -> pure (piId p)
                    [] ->
                        throwLarch
                            ( "build-dependency `"
                                ++ n
                                ++ "` of `"
                                ++ mName m
                                ++ "` is not bundled with the toolchain\n\n"
                                ++ "note: build scripts can only use toolchain packages for now"
                            )
            let sup = supportDir ctx
            writeIfChanged (sup </> "Larch" </> "BuildScript.hs") buildScriptModule
            let flags =
                    ["-package-env=-", "-hide-all-packages", "-no-user-package-db", "-v0", "-XGHC2024"]
                        ++ concat [["-package-id", i] | i <- ids]
                        ++ ["-fdiagnostics-color=always" | cColor ctx]
                        ++ ["--make", "-O0", "-i", "-i" ++ sup, "-outputdir", dir </> "obj", "-o", exe]
                        ++ ["-threaded", "-L" ++ tcStaticDir tc]
                        ++ ["-w" | not (uLocal u)]
                        ++ [script]
                compileFp = dir </> "compile-fingerprint"
            fp <- fingerprint [script, sup </> "Larch" </> "BuildScript.hs"] flags
            ok <- fresh compileFp fp [exe]
            unless ok $ do
                announce u "Compiling"
                createDirectoryIfMissing True dir
                ghc ctx u "build script" flags
                saveFingerprint compileFp fp
            -- run, unless its declared inputs are unchanged since the last run
            hasOutput <- doesFileExist outputFile
            prev <- if hasOutput then Just <$> readStrict outputFile else pure Nothing
            upToDate <- case prev of
                Nothing -> pure False
                Just out -> do
                    rfp <- runFingerprint (parseDirectives (mRoot m) out)
                    fresh runFpFile rfp [outputFile]
            (out, ran) <-
                if upToDate
                    then pure (fromMaybe "" prev, False)
                    else do
                        announce u "Compiling"
                        createDirectoryIfMissing True outDir
                        info <- ghcInfo tc
                        let vars =
                                [ ("LARCH_OUT_DIR", outDir)
                                , ("LARCH_MANIFEST_DIR", mRoot m)
                                , ("LARCH_PKG_NAME", mName m)
                                , ("LARCH_PKG_VERSION", showVersion (mVersion m))
                                , ("LARCH_PROFILE", profileDir (cProfile ctx))
                                , ("LARCH_TARGET", either (const "unknown") id currentPlatform)
                                , ("LARCH_GHC", tcExe tc "ghc")
                                , ("LARCH_GHC_VERSION", tcVersion tc)
                                , ("LARCH_CC", fromMaybe "cc" (lookup "C compiler command" info))
                                ]
                            env' = vars ++ [kv | kv@(k, _) <- cEnv ctx, k `notElem` map fst vars]
                        (ec, o, e) <- readCreateProcessWithExitCode (proc exe []){cwd = Just (mRoot m), env = Just env'} ""
                        case ec of
                            ExitSuccess -> pure ()
                            ExitFailure _ -> do
                                errorMsg
                                    ( "failed to run custom build command for `"
                                        ++ unitLabel u
                                        ++ "`\n\n"
                                        ++ "--- stdout\n"
                                        ++ o
                                        ++ "\n--- stderr\n"
                                        ++ e
                                    )
                                exitWith (ExitFailure 101)
                        unless (null e) (putStr e)
                        writeFile outputFile o
                        rfp <- runFingerprint (parseDirectives (mRoot m) o)
                        saveFingerprint runFpFile rfp
                        pure (o, True)
            let d = parseDirectives (mRoot m) out
            when (uLocal u && ran) $ do
                forM_ (dWarnings d) $ \w -> warn (mName m ++ "@" ++ showVersion (mVersion m) ++ ": " ++ w)
                forM_ (nub (dUnknown d)) $ \k -> warn ("Build.hs of `" ++ mName m ++ "` printed unknown directive `larch:" ++ k ++ "`")
            pure d
  where
    -- Without rerun-if-changed, any change in the package reruns the script.
    runFingerprint d = do
        let m = uM u
        files <-
            if null (dRerunFiles d)
                then do
                    srcs <- allFilesUnder (srcDir m)
                    pure ([mRoot m </> "Build.hs", mRoot m </> manifestName] ++ srcs)
                else concat <$> mapM allFilesUnder ((mRoot m </> "Build.hs") : dRerunFiles d)
        envs <- forM (dRerunEnv d) $ \k -> (,) k <$> lookupEnv k
        fingerprint files [show envs, profileDir (cProfile ctx)]
    readStrict f = do
        s <- readFile f
        length s `seq` pure s

-- | Run the build script and compile C sources (once per unit and run).
prepareNative :: Ctx -> Unit -> IO Native
prepareNative ctx u = do
    cached <- readIORef (uNative u)
    case cached of
        Just nv -> pure nv
        Nothing -> do
            d <- runBuildScript ctx u
            let m = uM u
                root = mRoot m
            declared <- concat <$> mapM (expandGlob root) (mCSources m)
            let cfiles = declared ++ reverse (dCSources d)
                incl = map (root </>) (mIncludeDirs m) ++ reverse (dIncludeDirs d)
                ccOpts = mCcOptions m ++ reverse (dCcOpts d)
                genDir = unitBuildDir ctx u </> "out" </> "hs"
            hasGen <- doesDirectoryExist genDir
            genFiles <- if hasGen then listHs genDir "" else pure []
            headers <- concat <$> mapM allFilesUnder incl
            objs <- forM cfiles $ \c -> compileC ctx u c incl ccOpts headers
            let nv =
                    Native
                        { nvGhcOpts = reverse (dGhcOpts d)
                        , nvHsDirs = [genDir | hasGen]
                        , nvHsMods = mapMaybe fileToModule genFiles
                        , nvObjects = objs
                        , nvIncludeDirs = incl
                        , nvLibs = mExtraLibs m ++ reverse (dLibs d)
                        , nvLibDirs = map (root </>) (mExtraLibDirs m) ++ reverse (dLibDirs d)
                        , nvInputs = map (genDir </>) genFiles ++ headers
                        }
            writeIORef (uNative u) (Just nv)
            pure nv

-- | @cbits/*.c@-style globs (a @*@ in the last path component only).
expandGlob :: FilePath -> String -> IO [FilePath]
expandGlob root pat
    | '*' `notElem` pat = do
        let f = root </> pat
        ok <- doesFileExist f
        unless ok $ throwLarch ("c-source `" ++ pat ++ "` does not exist")
        pure [f]
    | otherwise = do
        let dir = root </> takeDirectory pat
            (pre, post) = break (== '*') (takeFileName pat)
            suf = drop 1 post
        ok <- doesDirectoryExist dir
        es <- if ok then sort <$> listDirectory dir else pure []
        pure [dir </> e | e <- es, pre `isPrefixOf` e, suf `isSuffixOf` e, length e >= length pre + length suf]

compileC :: Ctx -> Unit -> FilePath -> [FilePath] -> [String] -> [FilePath] -> IO FilePath
compileC ctx u c incl ccOpts headers = do
    let rel = makeRelative (mRoot (uM u)) c
        obj = unitBuildDir ctx u </> "cbits" </> (map (\x -> if x == '/' then '_' else x) (dropExtension rel) ++ ".o")
        fpFile = cTarget ctx </> ".fingerprint" </> (nName (uNode u) ++ "-c-" ++ takeFileName obj)
        flags =
            ["-package-env=-", "-no-user-package-db", "-v0", "-c", c, "-o", obj]
                ++ map ("-I" ++) incl
                ++ map ("-optc" ++) (ccOpts ++ (if cProfile ctx == Release then ["-O2"] else []))
                ++ ["-optc-w" | not (uLocal u)]
    fp <- fingerprint (c : headers) flags
    ok <- fresh fpFile fp [obj]
    unless ok $ do
        announce u "Compiling"
        createDirectoryIfMissing True (takeDirectory obj)
        ghc ctx u ("C source " ++ rel) flags
        saveFingerprint fpFile fp
    pure obj

------------------------------------------------------------------------------
-- Library

-- | Library modules (from src/ and generated by the build script) with their files.
libModuleFiles :: Unit -> Native -> IO [(String, FilePath)]
libModuleFiles u nv = do
    let m = uM u
    gen <- forM (nvHsDirs nv) $ \d -> map (\f -> (f, d </> f)) <$> listHs d ""
    pure $
        [(mo, srcDir m </> (map (\c -> if c == '.' then '/' else c) mo ++ ".hs")) | mo <- lModules (uLayout u)]
            ++ [(mo, p) | (f, p) <- concat gen, Just mo <- [fileToModule f]]

buildLib :: Ctx -> Unit -> IO ()
buildLib ctx u = do
    nv <- prepareNative ctx u
    let m = uM u
        out = libOut ctx u
        uid = uUid u
        archive = libArchive ctx u
        conf = packageDb ctx </> (uid ++ ".conf")
        fpFile = cTarget ctx </> ".fingerprint" </> (mName m ++ "-lib")
        mods = lModules (uLayout u) ++ nvHsMods nv
        flags =
            commonFlags ctx u
                ++ optFlags (cProfile ctx)
                ++ ["--make", "-no-link", "-j"]
                ++ ["-this-unit-id", uid, "-this-package-name", mName m]
                ++ ["-i", "-i" ++ srcDir m, "-outputdir", out]
                ++ nativeFlags nv
                ++ userFlags u
                ++ mods
        depArchives = [libArchive ctx (cUnits ctx M.! d) | d <- uDepUnits u]
    unless (null mods) $ do
        inputs <- allSourcesUnder [srcDir m]
        fp <- fingerprint ((mRoot m </> manifestName) : depArchives ++ inputs ++ nvInputs nv ++ nvObjects nv) (flags ++ nvLibs nv ++ nvLibDirs nv)
        ok <- fresh fpFile fp [archive, conf]
        unless ok $ do
            announce u "Compiling"
            ghc ctx u "lib" flags
            objs <- findObjects out
            removePathForcibly archive
            info <- ghcInfo (cTc ctx)
            let ar = fromMaybe "ar" (lookup "ar command" info)
            runOrFail (Just (cEnv ctx)) ar (["rcs", archive] ++ objs ++ nvObjects nv)
            registerLib ctx u nv mods
            saveFingerprint fpFile fp

findObjects :: FilePath -> IO [FilePath]
findObjects dir = do
    entries <- listDirectory dir
    fmap concat . forM entries $ \e -> do
        let p = dir </> e
        isDir <- doesDirectoryExist p
        if isDir then findObjects p else pure [p | takeExtension e == ".o"]

{- | Register a freshly built library in target/<profile>/package.db so
dependents link against it (what Cabal's "inplace" registration does).
-}
registerLib :: Ctx -> Unit -> Native -> [String] -> IO ()
registerLib ctx u nv mods = do
    let m = uM u
        uid = uUid u
        out = libOut ctx u
        db = packageDb ctx
        q = show -- ghc-pkg accepts Haskell string literals for paths
        qs = unwords . map q
    writeFile (db </> (uid ++ ".conf")) $
        unlines
            [ "name: " ++ mName m
            , "version: " ++ showVersion (mVersion m)
            , "visibility: public"
            , "id: " ++ uid
            , "key: " ++ uid
            , "abi: inplace"
            , "exposed: True"
            , "exposed-modules: " ++ unwords mods
            , "import-dirs: " ++ q out
            , "library-dirs: " ++ qs (out : nvLibDirs nv)
            , "library-dirs-static: " ++ qs (out : nvLibDirs nv)
            , "hs-libraries: HS" ++ uid
            , "extra-libraries: " ++ unwords (nvLibs nv)
            , "include-dirs: " ++ qs (nvIncludeDirs nv)
            , "depends: " ++ unwords (uDepIds u)
            ]
    runOrFail (Just (cEnv ctx)) (tcExe (cTc ctx) "ghc-pkg") ["--package-db=" ++ db, "recache"]

------------------------------------------------------------------------------
-- Binaries

binExe :: Ctx -> Bin -> FilePath
binExe ctx b = cTarget ctx </> binName b

buildBin :: Ctx -> Bin -> IO ()
buildBin ctx b = do
    let u = cRoot ctx
    nv <- prepareNative ctx u
    let m = uM u
        tc = cTc ctx
        out = cTarget ctx </> "build" </> mName m </> "bin" </> binName b
        exe = binExe ctx b
        fpFile = cTarget ctx </> ".fingerprint" </> (mName m ++ "-bin-" ++ binName b)
        libFlags
            | hasLib ctx = ["-package-id", uUid u]
            | otherwise = nativeLinkFlags nv
        flags =
            commonFlags ctx u
                ++ optFlags (cProfile ctx)
                ++ libFlags
                ++ ["--make", "-j", "-i"]
                ++ map ("-i" ++) (binSrcDirs b)
                ++ ["-outputdir", out, "-o", exe]
                ++ ["-threaded", "-rtsopts", "-L" ++ tcStaticDir tc]
                ++ nativeFlags nv
                ++ userFlags u
                ++ [binMain b]
        archives = [libArchive ctx u | hasLib ctx] ++ [libArchive ctx (cUnits ctx M.! d) | d <- uDepUnits u]
    srcs <- allSourcesUnder (binSrcDirs b)
    fp <- fingerprint ([mRoot m </> manifestName, binMain b] ++ archives ++ srcs ++ nvObjects nv) flags
    ok <- fresh fpFile fp [exe]
    unless ok $ do
        announce u "Compiling"
        createDirectoryIfMissing True (takeDirectory exe)
        ghc ctx u ("bin \"" ++ binName b ++ "\"") flags
        saveFingerprint fpFile fp

------------------------------------------------------------------------------
-- Commands

timed :: Ctx -> IO a -> IO a
timed ctx act = do
    t0 <- getMonotonicTime
    r <- act
    t1 <- getMonotonicTime
    status "Finished" (profileLabel (cProfile ctx) ++ " target(s) in " ++ showFFloat (Just 2) (t1 - t0) "s")
    pure r

{- | Build dependency libraries (not the root package); with @dev@, also the
dev-dependencies.
-}
buildDeps :: Ctx -> Bool -> IO ()
buildDeps ctx dev =
    forM_ (init (cOrder ctx)) $ \n ->
        when (dev || n `elem` cNormal ctx) $ buildLib ctx (cUnits ctx M.! n)

build :: Ctx -> IO ()
build ctx
    | mCompiler (cM ctx) == Lhc = mapM_ (lhcBuildBin ctx) (lBins (cLayout ctx))
    | otherwise = do
        buildDeps ctx False
        buildLib ctx (cRoot ctx)
        mapM_ (buildBin ctx) (lBins (cLayout ctx))

buildCmd :: Profile -> IO ()
buildCmd prof = do
    ctx <- mkCtx prof
    timed ctx (build ctx)

checkCmd :: IO ()
checkCmd = do
    ctx <- mkCtx Dev
    if mCompiler (cM ctx) == Lhc then lhcCheck ctx else ghcCheck ctx

ghcCheck :: Ctx -> IO ()
ghcCheck ctx = do
    let m = cM ctx
        u = cRoot ctx
        dir = cTarget ctx </> "check" </> mName m
    timed ctx $ do
        buildDeps ctx False
        nv <- prepareNative ctx u
        let base = commonFlags ctx u ++ ["--make", "-fno-code", "-fwrite-interface", "-j"]
            mods = lModules (cLayout ctx) ++ nvHsMods nv
        status "Checking" (pkgLabel m)
        unless (null mods)
            $ ghc ctx u "lib"
            $ base
                ++ ["-this-unit-id", uUid u, "-i", "-i" ++ srcDir m, "-outputdir", dir </> "lib"]
                ++ nativeFlags nv
                ++ mGhcOptions m
                ++ mods
        forM_ (lBins (cLayout ctx)) $ \b ->
            ghc ctx u ("bin \"" ++ binName b ++ "\"") $
                base
                    ++ ["-i", "-i" ++ srcDir m]
                    ++ map ("-i" ++) (binSrcDirs b)
                    ++ ["-outputdir", dir </> "bin" </> binName b]
                    ++ nativeFlags nv
                    ++ mGhcOptions m
                    ++ [binMain b]

pickBin :: Ctx -> String -> Maybe String -> IO Bin
pickBin ctx cmd which = do
    let m = cM ctx
        bins = lBins (cLayout ctx)
        names = map binName bins
    case which of
        Just n -> case filter ((== n) . binName) bins of
            (x : _) -> pure x
            [] -> throwLarch ("no bin target named `" ++ n ++ "`\n\nhelp: available binaries: " ++ unwords names)
        Nothing -> case bins of
            [x] -> pure x
            [] -> throwLarch ("a bin target must be available for `larch " ++ cmd ++ "`; package `" ++ mName m ++ "` has only a library")
            _ -> case filter ((== mName m) . binName) bins of
                (x : _) -> pure x
                [] ->
                    throwLarch
                        ( "`larch "
                            ++ cmd
                            ++ "` could not determine which binary to use; use the `--bin` option\n"
                            ++ "available binaries: "
                            ++ unwords names
                        )

runCmd :: Profile -> Maybe String -> [String] -> IO ()
runCmd prof which args = do
    ctx <- mkCtx prof
    b <- pickBin ctx "run" which
    timed ctx (build ctx)
    let exe = binExe ctx b
        shown = makeRelative (mRoot (cM ctx)) exe
    status "Running" ("`" ++ unwords (shown : args) ++ "`")
    execReplace (Just (cEnv ctx)) exe args

{- | @larch repl@: ghci with the library (or a binary) loaded from source and
the dependencies (including dev-dependencies) as compiled packages.
-}
replCmd :: Maybe String -> [String] -> IO ()
replCmd which extra = do
    ctx <- mkCtx Dev
    when (mCompiler (cM ctx) == Lhc) $ throwLarch "`larch repl` is not available for lhc packages yet"
    let u = cRoot ctx
        m = uM u
    buildDeps ctx True
    nv <- prepareNative ctx u
    targets <- case which of
        Nothing | hasLib ctx || not (null (nvHsMods nv)) -> pure (lModules (cLayout ctx) ++ nvHsMods nv)
        _ -> do
            b <- pickBin ctx "repl" which
            pure (["-i" ++ d | d <- binSrcDirs b] ++ [binMain b])
    let flags =
            filter (`notElem` ["-v0", "-fdiagnostics-color=always"]) (commonFlags ctx u)
                ++ concat [["-package-id", i] | i <- uDevIds u]
                ++ ["-i", "-i" ++ srcDir m]
                ++ nativeFlags nv
                ++ nativeLinkFlags nv
                ++ mGhcOptions m
                ++ extra
    status "Starting" ("ghci for " ++ pkgLabel m)
    execReplace (Just (cEnv ctx)) (tcExe (cTc ctx) "ghc") (["--interactive"] ++ flags ++ targets)

cleanCmd :: IO ()
cleanCmd = do
    root <- getCurrentDirectory >>= findProjectRoot
    target <- targetDir root
    exists <- doesDirectoryExist target
    when exists (removeDirectoryRecursive target)
    status "Removed" (if exists then "target directory" else "nothing to clean")

-- | @larch tree@: the resolved dependency graph.
treeCmd :: IO ()
treeCmd = do
    root <- getCurrentDirectory >>= findProjectRoot
    m <- loadManifest root
    tc <- activeToolchain Nothing root
    env0 <- toolEnv tc
    g <- resolveGraph tc env0 m UseLock
    seen <- newIORef ([] :: [String])
    let label n =
            nName n
                ++ " v"
                ++ showVersion (nVersion n)
                ++ case nSource n of
                    SRoot -> " (" ++ mRoot m ++ ")"
                    s -> sourceLabel s
        go :: String -> [String] -> IO ()
        go prefix deps = do
            let kids = [gNodes g M.! d | d <- sort deps]
            forM_ (zip [1 :: Int ..] kids) $ \(i, k) -> do
                let lastOne = i == length kids
                s <- readIORef seen
                let repeated = nName k `elem` s && not (null (nDeps k))
                putStrLn (prefix ++ (if lastOne then "\x2514\x2500\x2500 " else "\x251c\x2500\x2500 ") ++ label k ++ (if repeated then " (*)" else ""))
                unless repeated $ do
                    modifyIORef' seen (nName k :)
                    go (prefix ++ (if lastOne then "    " else "\x2502   ")) (nDeps k)
    putStrLn (label (gRoot g))
    go "" (nDeps (gRoot g))
    unless (null (nDevDeps (gRoot g))) $ do
        putStrLn "[dev-dependencies]"
        go "" (nDevDeps (gRoot g))

------------------------------------------------------------------------------
-- IDE support (used by larch-analyzer's hie-bios cradle)

{- | GHC flags for loading @file@ in an IDE session: the package itself as
source, dependencies as compiled packages. Test files also see the
dev-dependencies and "Larch.Test"; Build.hs sees "Larch.BuildScript".
-}
ideFlags :: FilePath -> IO [String]
ideFlags file0 = do
    file <- makeAbsolute file0
    root <-
        findUpwards manifestName (takeDirectory file)
            >>= maybe (throwLarch ("`" ++ file ++ "` is not inside a larch package")) pure
    ws <- loadWorkspace root
    when (isJust ws) $
        throwLarch ("`" ++ file ++ "` is not part of any package: the nearest " ++ manifestName ++ " (" ++ root ++ ") is a workspace, not a package")
    m0 <- loadManifest root
    if mCompiler m0 == Lhc then lhcIdeFlags m0 else ghcIdeFlags file root

ghcIdeFlags :: FilePath -> FilePath -> IO [String]
ghcIdeFlags file root = do
    ctx <- mkCtxAt Dev UseLock root
    let u = cRoot ctx
        m = uM u
        sup = supportDir ctx
        under d = addTrailingPathSeparator d `isPrefixOf` file
        base = ["-package-env=-", "-hide-all-packages", "-no-user-package-db", "-package-db", packageDb ctx]
        tcId n = [piId p | p <- gToolchain (cGraph ctx), piName p == n]
    if file == root </> "Build.hs"
        then do
            writeIfChanged (sup </> "Larch" </> "BuildScript.hs") buildScriptModule
            pure $
                base
                    ++ ["-XGHC2024"]
                    ++ concat [["-package-id", i] | n <- ["base", "directory", "filepath", "process"] ++ map depName (mBuildDeps m), i <- tcId n]
                    ++ ["-i", "-i" ++ sup]
        else do
            let isTest = under (root </> "tests")
            buildDeps ctx isTest
            nv <- prepareNative ctx u
            when isTest $ writeIfChanged (sup </> "Larch" </> "Test.hs") testModule
            let ownDirs = [d | b <- lBins (uLayout u), d <- binSrcDirs b, under d]
            pure $
                base
                    ++ ["-X" ++ mEdition m]
                    ++ map ("-X" ++) (mExtensions m)
                    ++ concat [["-package-id", i] | i <- uDepIds u ++ (if isTest then uDevIds u else [])]
                    ++ ["-i", "-i" ++ srcDir m]
                    ++ map ("-i" ++) ownDirs
                    ++ (if isTest then ["-i" ++ (root </> "tests"), "-i" ++ sup] else [])
                    ++ nativeFlags nv
                    ++ mGhcOptions m

-- | Files whose change should make the IDE reload the session.
ideDeps :: FilePath -> IO [FilePath]
ideDeps file0 = do
    file <- makeAbsolute file0
    mroot <- findUpwards manifestName (takeDirectory file)
    case mroot of
        Nothing -> pure []
        Just root -> do
            lock <- (</> lockName) <$> lockDir root
            let candidates = [root </> "larch-toolchain.toml", lock, root </> "Build.hs"]
            present <- filterM doesFileExist candidates
            pure ((root </> manifestName) : present)

------------------------------------------------------------------------------
-- lhc
--
-- Packages with @compiler = "lhc"@ are compiled by lhc, which owns the
-- language setup (core library, rebindable syntax, ...): larch asks it for
-- the GHC flags editors need instead of keeping a copy.

{- | The lhc executable: @$LHC@, else one built in an enclosing Cargo
workspace (developing lhc itself: the newest of @target/{release,debug}/lhc@),
else @lhc@ on the PATH.
-}
findLhc :: FilePath -> IO FilePath
findLhc root = do
    env' <- lookupEnv "LHC"
    case env' of
        Just p | not (null p) -> pure p
        _ -> do
            let up dir = do
                    let cands = [dir </> "target" </> p </> "lhc" | p <- ["release", "debug"]]
                    found <- filterM doesFileExist cands
                    if not (null found)
                        then do
                            ts <- mapM getModificationTime found
                            pure (Just (snd (maximum (zip ts found))))
                        else let d = takeDirectory dir in if d == dir then pure Nothing else up d
            local <- up root
            onPath <- findExe "lhc"
            maybe
                (throwLarch "lhc not found: set $LHC, put `lhc` on the PATH, or build it (`cargo build --release` in the larch repository)")
                pure
                (local <|> onPath)

-- | Module directories for a binary: the package's @src/@ and its own.
lhcIncludes :: Manifest -> Bin -> [String]
lhcIncludes m b = concat [["-i", d] | d <- srcDir m : binSrcDirs b]

-- | The core library directory lhc compiles against (from its flags).
lhcCoreDir :: FilePath -> IO (Maybe FilePath)
lhcCoreDir lhc = do
    flags <- lines <$> readOrFail Nothing lhc ["ide-flags"]
    pure (case [d | f <- flags, Just d <- [stripPrefix "-i" f], not (null d)] of (d : _) -> Just d; [] -> Nothing)

lhcBuildBin :: Ctx -> Bin -> IO ()
lhcBuildBin ctx b = do
    let u = cRoot ctx
        m = uM u
        exe = binExe ctx b
        fpFile = cTarget ctx </> ".fingerprint" </> (mName m ++ "-lhc-bin-" ++ binName b)
    lhc <- findLhc (mRoot m)
    core <- lhcCoreDir lhc
    let args = ["build"] ++ lhcIncludes m b ++ [binMain b, "-o", exe]
    srcs <- allSourcesUnder (srcDir m : binSrcDirs b)
    coreSrcs <- maybe (pure []) (\d -> allSourcesUnder [d]) core
    fp <- fingerprint ([mRoot m </> manifestName, binMain b, lhc] ++ srcs ++ coreSrcs) args
    ok <- fresh fpFile fp [exe]
    unless ok $ do
        announce u "Compiling"
        createDirectoryIfMissing True (takeDirectory exe)
        runOrFail Nothing lhc args
        saveFingerprint fpFile fp

lhcCheck :: Ctx -> IO ()
lhcCheck ctx = do
    let m = cM ctx
    lhc <- findLhc (mRoot m)
    timed ctx $ do
        status "Checking" (pkgLabel m)
        forM_ (lBins (cLayout ctx)) $ \b -> runOrFail Nothing lhc (["check"] ++ lhcIncludes m b ++ [binMain b])

{- | Editor flags for a file of an lhc package: lhc's language, the core
library's modules as targets, and the module directories of every lhc
package in the enclosing workspace (or just this one, outside a workspace).

HLS makes one unit per distinct set of flags, and a file belongs to one unit
only. If each package had its own flags, the core modules would belong to
whichever package was opened first and every other package would fail to
import the Prelude. So all lhc packages of a workspace, and the core library
itself, share one set of flags, hence one unit.
-}
lhcIdeFlags :: Manifest -> IO [String]
lhcIdeFlags m = do
    lhc <- findLhc (mRoot m)
    ws <- enclosingWorkspace (mRoot m)
    pkgs <- case ws of
        Nothing -> pure [m]
        Just w -> do
            ms <- mapM loadManifest (wMembers w)
            pure [p | p <- ms, mCompiler p == Lhc]
    core <- traverse makeAbsolute =<< lhcCoreDir lhc
    let pkgDirs p = do
            let bin = srcDir p </> "bin"
            hasBin <- doesDirectoryExist bin
            subs <- if hasBin then map (bin </>) <$> listDirectory bin else pure []
            filterM doesDirectoryExist (srcDir p : subs)
    dirs <- filter ((/= core) . Just) . sort . nub <$> (mapM makeAbsolute . concat =<< mapM pkgDirs (m : pkgs))
    flags <- lines <$> readOrFail Nothing lhc (["ide-flags"] ++ concat [["-i", d] | d <- dirs])
    coreSrcs <- maybe (pure []) (\d -> allSourcesUnder [d]) core
    pure (flags ++ coreSrcs)
  where
    -- The nearest workspace above the package, member or not (the core
    -- library is not a member, but shares the workspace's session).
    enclosingWorkspace dir = do
        let parent = takeDirectory dir
        if parent == dir
            then pure Nothing
            else loadWorkspace parent >>= maybe (enclosingWorkspace parent) (pure . Just)
