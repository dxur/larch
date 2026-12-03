{- | @larch doc@: HTML documentation with the toolchain's haddock.

> target/doc/<pkg>/index.html

Every package in the build gets its own directory; links between them (and
to the toolchain's bundled docs for base, containers, ...) work offline.

haddock is a dynamically linked GHC session and wants @.dyn_hi@ interfaces,
while larch builds static libraries. So documenting a package also keeps
the interfaces haddock produced (@target/doc/.iface/<pkg>@) and registers
them in a docs-only package db that shadows the build db for the packages
documented after it.
-}
module Larch.Doc (
    docCmd,
) where

import Control.Monad
import Data.Map.Strict qualified as M
import Larch.Build
import Larch.Manifest
import Larch.Process
import Larch.Resolve
import Larch.Term
import Larch.Toolchain
import Larch.Version
import System.Directory
import System.Exit
import System.FilePath

docCmd :: Bool -> Bool -> IO ()
docCmd open noDeps = do
    ctx <- mkCtx Dev
    if mCompiler (uM (cRoot ctx)) == Lhc
        then status "Skipping" (mName (uM (cRoot ctx)) ++ " (no documentation for lhc packages yet)")
        else docGhc open noDeps ctx

docGhc :: Bool -> Bool -> Ctx -> IO ()
docGhc open noDeps ctx = do
    let root = cRoot ctx
        docRoot = takeDirectory (cTarget ctx) </> "doc"
        deps = [cUnits ctx M.! n | n <- init (cOrder ctx), n `elem` cNormal ctx]
    unless (hasLib ctx) $
        throwLarch ("package `" ++ mName (uM root) ++ "` has no library to document")
    timed ctx $ do
        buildDeps ctx False
        let db = docRoot </> ".package.db"
        hasDb <- doesFileExist (db </> "package.cache")
        unless hasDb $ do
            createDirectoryIfMissing True db
            runOrFail (Just (cEnv ctx)) (tcExe (cTc ctx) "ghc-pkg") ["--package-db=" ++ db, "recache"]
        forM_ (if noDeps then [] else deps) $ \u -> do
            let iface = docRoot </> pkg u </> (pkg u ++ ".haddock")
            done <- doesFileExist iface
            unless done (document ctx docRoot u)
        document ctx docRoot root
    let index = docRoot </> pkg root </> "index.html"
    status "Generated" index
    when open $ do
        opener <- findExe "xdg-open"
        case opener of
            Just x -> void (runCode Nothing x [index])
            Nothing -> warn "`xdg-open` not found; open the file above in a browser"
  where
    pkg = mName . uM

document :: Ctx -> FilePath -> Unit -> IO ()
document ctx docRoot u = do
    nv <- prepareNative ctx u
    files <- map snd <$> libModuleFiles u nv
    let m = uM u
        tc = cTc ctx
        name = mName m
        out = docRoot </> name
        db = docRoot </> ".package.db"
        ifaceDir = docRoot </> ".iface" </> name
        g = cGraph ctx
        depUnits = [cUnits ctx M.! d | d <- uDepUnits u]
        tcNodes = [n | n <- M.elems (gNodes g), isToolchain (nSource n)]
        tcIfaces =
            [ (html, html </> (piName p ++ ".haddock"))
            | p <- gToolchain g
            , piName p `elem` ("base" : map nName tcNodes)
            , let html = tcDir tc </> "doc" </> "html" </> "libraries" </> piId p
            ]
        ghcFlags =
            filter (/= "-fdiagnostics-color=always") (commonFlags ctx u)
                ++ ["-this-unit-id", uUid u, "-i", "-i" ++ srcDir m]
                ++ map ("-i" ++) (nvHsDirs nv)
                ++ map ("-I" ++) (nvIncludeDirs nv)
                ++ nvGhcOpts nv
                ++ ["-package-db", db, "-fwrite-interface", "-outputdir", ifaceDir, "-w"]
    existing <- filterM (doesFileExist . snd) tcIfaces
    status "Documenting" (name ++ " v" ++ showVersion (mVersion m))
    createDirectoryIfMissing True out
    let args =
            ["-B" ++ tcLibDir tc, "-l" ++ tcLibDir tc]
                ++ ["--html", "--hyperlinked-source", "--quickjump", "--verbosity=0", "--no-print-missing-docs", "--no-tmp-comp-dir"]
                ++ ["-o", out, "--title=" ++ name, "--package-name=" ++ name, "--package-version=" ++ showVersion (mVersion m)]
                ++ ["--dump-interface=" ++ (out </> (name ++ ".haddock"))]
                ++ ["--read-interface=../" ++ mName (uM d) ++ "," ++ (docRoot </> mName (uM d) </> (mName (uM d) ++ ".haddock")) | d <- depUnits]
                ++ ["--read-interface=" ++ html ++ "," ++ f | (html, f) <- existing]
                ++ map ("--optghc=" ++) ghcFlags
                ++ files
    ec <- runCode (Just (cEnv ctx)) (tcExe tc "haddock") args
    unless (ec == ExitSuccess) $ do
        errorMsg ("could not document `" ++ name ++ "`")
        exitWith (ExitFailure 101)
    mods <- map fst <$> libModuleFiles u nv
    writeFile (db </> (uUid u ++ ".conf")) $
        unlines
            [ "name: " ++ name
            , "version: " ++ showVersion (mVersion m)
            , "id: " ++ uUid u
            , "key: " ++ uUid u
            , "abi: inplace"
            , "exposed: True"
            , "exposed-modules: " ++ unwords mods
            , "import-dirs: " ++ show ifaceDir
            , "depends: " ++ unwords (uDepIds u)
            ]
    runOrFail (Just (cEnv ctx)) (tcExe tc "ghc-pkg") ["--package-db=" ++ db, "recache"]
