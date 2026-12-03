{- | @larch test@: test suites in @tests/@ and doctests in library comments.

> tests/arith.hs          a suite (one executable per file)
> tests/parser/Main.hs    a suite with private modules next to it
> tests/Common/Util.hs    anything else: helper modules, importable from suites

A suite either defines @main@ (a custom harness, run as-is; exit code
decides) or just top-level @test_*@ bindings of type @Assertion@ / @IO ()@
/ @Bool@, which larch discovers and runs with "Larch.Test" (generated, so
no dependencies are needed). Suites see the library, @[dependencies]@ and
@[dev-dependencies]@.

Doctests are @-- >>> expr@ lines followed by the expected output, run in
ghci with the module loaded from source (internal names are in scope).
-}
module Larch.Test (
    TestOpts (..),
    testCmd,
) where

import Control.Exception (evaluate)
import Control.Monad
import Data.Char (isAlphaNum, isSpace)
import Data.IORef
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, sort)
import Larch.Build
import Larch.Manifest
import Larch.Process (runCodeIn)
import Larch.Support
import Larch.Term
import Larch.Toolchain
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Process

data TestOpts = TestOpts
    { toSuite :: Maybe String
    -- ^ only this suite (@--test@)
    , toDocOnly :: Bool
    , toNoRun :: Bool
    , toRelease :: Bool
    , toFilter :: [String]
    -- ^ passed to every suite; also filters doctests by file
    }

data Suite = Suite
    { sName :: String
    , sFile :: FilePath
    , sDirs :: [FilePath]
    }

discoverSuites :: FilePath -> IO [Suite]
discoverSuites root = do
    let dir = root </> "tests"
    ok <- doesDirectoryExist dir
    es <- if ok then sort <$> listDirectory dir else pure []
    fmap concat . forM [e | e <- es, take 1 e /= "."] $ \e -> do
        isDir <- doesDirectoryExist (dir </> e)
        if isDir
            then do
                hasMain <- doesFileExist (dir </> e </> "Main.hs")
                pure [Suite e (dir </> e </> "Main.hs") [dir </> e] | hasMain]
            else pure [Suite (dropExtension e) (dir </> e) [] | takeExtension e == ".hs"]

testCmd :: TestOpts -> IO ()
testCmd o = do
    ctx <- mkCtx (if toRelease o then Release else Dev)
    if mCompiler (cM' ctx) == Lhc
        then status "Skipping" (mName (cM' ctx) ++ " (no test runner for lhc packages yet)")
        else testGhc o ctx
  where
    cM' = uM . cRoot

testGhc :: TestOpts -> Ctx -> IO ()
testGhc o ctx = do
    let u = cRoot ctx
        m = uM u
        root = mRoot m
    suites0 <- discoverSuites root
    suites <- case toSuite o of
        Nothing -> pure suites0
        Just n -> case filter ((== n) . sName) suites0 of
            [] -> throwLarch ("no test target named `" ++ n ++ "`\n\nhelp: available tests: " ++ unwords (map sName suites0))
            ss -> pure ss
    let runSuites = not (toDocOnly o)
        runDocs = toSuite o == Nothing
    exes <- timed ctx $ do
        buildDeps ctx True
        buildLib ctx u
        if runSuites then forM suites (buildSuite ctx) else pure []
    unless (toNoRun o) $ do
        failed <- newIORef ([] :: [String])
        forM_ (zip suites exes) $ \(s, exe) -> do
            status "Running" (makeRelative root (sFile s) ++ " (" ++ makeRelative root exe ++ ")")
            hFlush stdout
            ec <- runCodeIn (Just root) (Just (cEnv ctx)) exe (toFilter o)
            unless (ec == ExitSuccess) $ modifyIORef' failed (sName s :)
        when (runDocs && hasLib ctx) $ do
            ok <- docTests ctx (toFilter o)
            unless ok $ modifyIORef' failed ("doctests" :)
        fs <- reverse <$> readIORef failed
        hFlush stdout
        unless (null fs) $ do
            errorMsg
                ( "test failed: "
                    ++ unwords fs
                    ++ "\n\n"
                    ++ "help: to rerun one suite pass `--test <name>`; doctests run with `--doc`"
                )
            exitWith (ExitFailure 101)

------------------------------------------------------------------------------
-- Suites

-- | Compile a suite; returns the executable.
buildSuite :: Ctx -> Suite -> IO FilePath
buildSuite ctx s = do
    let u = cRoot ctx
        m = uM u
        root = mRoot m
        out = cTarget ctx </> "build" </> mName m </> "tests" </> sName s
        exe = cTarget ctx </> "tests" </> sName s
        sup = supportDir ctx
        fpFile = cTarget ctx </> ".fingerprint" </> (mName m ++ "-test-" ++ sName s)
    writeIfChanged (sup </> "Larch" </> "Test.hs") testModule
    src <- readFile (sFile s)
    _ <- evaluate (length src)
    nv <- prepareNative ctx u
    let header = moduleHeader src
        tests = discoverTests src
        customMain = definesMain src
    -- What GHC compiles: the suite itself (custom main), or a generated Main
    -- plus the suite as a module (with a header added when it has none).
    (targets, mainIs) <-
        if customMain
            then pure ([sFile s], [["-main-is", h] | Just h <- [header], h /= "Main"])
            else do
                when (null tests) $
                    warn ("`" ++ makeRelative root (sFile s) ++ "` has no `main` and no `test_*` functions")
                modName <- case header of
                    Just h -> pure h
                    Nothing -> do
                        let name = "Suite_" ++ map (\c -> if isAlphaNum c then c else '_') (sName s)
                        writeIfChanged (out </> "gen" </> (name ++ ".hs")) (addHeader name (sFile s) src)
                        pure name
                let suiteFile = case header of
                        Just _ -> sFile s
                        Nothing -> out </> "gen" </> (modName ++ ".hs")
                    mainFile = out </> "gen" </> "LarchTestMain.hs"
                writeIfChanged mainFile (harness modName tests)
                pure ([mainFile, suiteFile], [])
    let flags =
            commonFlags ctx u
                ++ concat [["-package-id", i] | i <- uDevIds u]
                ++ concat [["-package-id", uUid u] | hasLib ctx]
                ++ ["-O0", "--make", "-j", "-i", "-i" ++ (root </> "tests"), "-i" ++ sup]
                ++ map ("-i" ++) (sDirs s)
                ++ ["-outputdir", out </> "obj", "-o", exe]
                ++ ["-threaded", "-rtsopts", "-L" ++ tcStaticDir (cTc ctx)]
                ++ concat mainIs
                ++ mGhcOptions m
                ++ targets
    testSrcs <- listAllHs (root </> "tests")
    let libArchive = cTarget ctx </> "build" </> mName m </> "lib" </> ("libHS" ++ uUid u ++ ".a")
    fp <- fingerprint ([root </> manifestName, libArchive] ++ testSrcs ++ targets ++ nvObjects nv) flags
    ok <- fresh fpFile fp [exe]
    unless ok $ do
        status "Compiling" (mName m ++ " (test \"" ++ sName s ++ "\")")
        createDirectoryIfMissing True (takeDirectory exe)
        ghc ctx u ("test \"" ++ sName s ++ "\"") flags
        saveFingerprint fpFile fp
    pure exe

listAllHs :: FilePath -> IO [FilePath]
listAllHs d = do
    ok <- doesDirectoryExist d
    if ok then map (d </>) <$> listHs d "" else pure []

-- | The module name if the file has a @module X@ header.
moduleHeader :: String -> Maybe String
moduleHeader src = case [l | l <- lines src, "module " `isPrefixOf` l] of
    (l : _) -> Just (takeWhile (\c -> isAlphaNum c || c `elem` "._'") (dropWhile isSpace (drop 7 l)))
    [] -> Nothing

definesMain :: String -> Bool
definesMain src = any isMain (lines src)
  where
    isMain l = case stripWord "main" l of
        Just rest -> let r = dropWhile isSpace rest in "::" `isPrefixOf` r || "=" `isPrefixOf` r
        Nothing -> False

stripWord :: String -> String -> Maybe String
stripWord w l
    | w `isPrefixOf` l, (c : _) <- drop (length w) l, not (isAlphaNum c || c `elem` "_'") = Just (drop (length w) l)
    | otherwise = Nothing

-- | Top-level @test_x :: T@ signatures; @True@ when T is @Bool@.
discoverTests :: String -> [(String, Bool)]
discoverTests src =
    [ (name, isBool)
    | l <- lines src
    , "test_" `isPrefixOf` l
    , let name = takeWhile (\c -> isAlphaNum c || c `elem` "_'") l
          rest = dropWhile isSpace (drop (length name) l)
    , "::" `isPrefixOf` rest
    , let ty = trim (drop 2 rest)
          isBool = ty == "Bool"
    ]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

{- | Give a header-less suite a module header after its leading pragmas, with
a LINE pragma so errors point at the original file.
-}
addHeader :: String -> FilePath -> String -> String
addHeader name file src =
    let ls = lines src
        isPrelude l = let t = trim l in null t || "{-#" `isPrefixOf` t || "--" `isPrefixOf` t
        (pre, rest) = span isPrelude ls
     in unlines
            ( pre
                ++ ["module " ++ name ++ " where", "{-# LINE " ++ show (length pre + 1) ++ " " ++ show file ++ " #-}"]
                ++ rest
            )

harness :: String -> [(String, Bool)] -> String
harness modName tests =
    unlines
        [ "module Main (main) where"
        , ""
        , "import qualified Larch.Test"
        , "import qualified " ++ modName
        , ""
        , "main :: IO ()"
        , "main ="
        , "  Larch.Test.runTests"
        , "    [ " ++ joinWith "\n    , " (map entry tests)
        , "    ]"
        ]
  where
    entry (n, isBool) =
        let shown = show (drop 5 n)
            ref = modName ++ "." ++ n
         in if isBool
                then "(" ++ shown ++ ", Larch.Test.assertBool \"returned False\" " ++ ref ++ ")"
                else "(" ++ shown ++ ", " ++ ref ++ ")"
    joinWith sep xs = if null xs then "" else foldr1 (\a b -> a ++ sep ++ b) xs

------------------------------------------------------------------------------
-- Doctests

data Example = Example
    { exLine :: Int
    , exInputs :: [String]
    , exExpected :: [String]
    }

{- | Examples in comments: @-- >>> expr@ lines (and the same inside @{- -}@),
then expected output lines up to a blank comment line or the next @>>>@.
-}
parseExamples :: String -> [Example]
parseExamples src = go (bodies (zip [1 ..] (lines src)) False)
  where
    -- (line number, comment body or Nothing for non-comment lines)
    bodies [] _ = []
    bodies ((n, l) : rest) inBlock =
        let t = dropWhile isSpace l
         in if inBlock
                then (n, Just (beforeClose l)) : bodies rest (not ("-}" `isInfixOf` l))
                else
                    if "--" `isPrefixOf` t && not ("-->" `isPrefixOf` t)
                        then (n, Just (dropDashes t)) : bodies rest False
                        else
                            if "{-" `isPrefixOf` t && not ("{-#" `isPrefixOf` t)
                                then (n, Just (beforeClose (drop 2 t))) : bodies rest (not ("-}" `isInfixOf` t))
                                else (n, Nothing) : bodies rest False
    beforeClose x = case breakOn "-}" x of (a, _) -> a
    breakOn pat x = go' "" x
      where
        go' acc [] = (reverse acc, "")
        go' acc r@(c : cs)
            | pat `isPrefixOf` r = (reverse acc, r)
            | otherwise = go' (c : acc) cs
    dropDashes t = let r = dropWhile (== '-') t in if take 1 r == " " then drop 1 r else r
    prompt b = let t = dropWhile isSpace b in if ">>>" `isPrefixOf` t then Just (length b - length t, drop 3 t) else Nothing
    go [] = []
    go ((n, Just b) : rest)
        | Just (ind, _) <- prompt b =
            let (inputs, after) = span (\(_, mb) -> maybe False (\x -> prompt x /= Nothing) mb) ((n, Just b) : rest)
                (expected, rest') = span (\(_, mb) -> maybe False (\x -> not (all isSpace x) && prompt x == Nothing) mb) after
                ins = [trim i | (_, Just x) <- inputs, Just (_, i) <- [prompt x]]
                outs = [dropIndent ind x | (_, Just x) <- expected]
             in Example n ins outs : go rest'
    go (_ : rest) = go rest
    dropIndent k x = let (sp, r) = span (== ' ') x in drop k sp ++ r

-- | Run all doctests of the root library; returns whether they passed.
docTests :: Ctx -> [String] -> IO Bool
docTests ctx filters = do
    let u = cRoot ctx
        m = uM u
        root = mRoot m
    nv <- prepareNative ctx u
    files <- libModuleFiles u nv
    perModule <- fmap concat . forM files $ \(mo, f) -> do
        src <- readFile f
        _ <- evaluate (length src)
        let rel = makeRelative root f
            exs = parseExamples src
            keep = null filters || any (`isInfixOf` rel) filters
        pure [(mo, rel, exs) | keep, not (null exs)]
    status "Doc-tests" (mName m)
    let total = sum [length exs | (_, _, exs) <- perModule]
    putStrLn ""
    putStrLn ("running " ++ show total ++ " test" ++ (if total == 1 then "" else "s"))
    results <- fmap concat . forM perModule $ \(mo, rel, exs) -> do
        outs <- runGhci ctx nv mo exs
        forM (zip exs outs) $ \(ex, out) -> do
            let name = rel ++ " (line " ++ show (exLine ex) ++ ")"
                want = normalise' (map (\l -> if trim l == "<BLANKLINE>" then "" else l) (exExpected ex))
                got = normalise' (lines out)
                ok = want == got
            putStrLn ("test " ++ name ++ " ... " ++ if ok then "ok" else "FAILED")
            pure (name, ex, got, ok)
    let failures = [(n, ex, got) | (n, ex, got, False) <- results]
    unless (null failures) $ do
        putStrLn "\nfailures:\n"
        forM_ failures $ \(n, ex, got) ->
            putStrLn $
                "---- "
                    ++ n
                    ++ " ----\n"
                    ++ unlines (map (">>> " ++) (exInputs ex))
                    ++ "expected:\n"
                    ++ unlines (map ("    " ++) (exExpected ex))
                    ++ "     got:\n"
                    ++ unlines (map ("    " ++) got)
    putStrLn
        ( "\ntest result: "
            ++ (if null failures then "ok" else "FAILED")
            ++ ". "
            ++ show (length results - length failures)
            ++ " passed; "
            ++ show (length failures)
            ++ " failed\n"
        )
    pure (null failures)
  where
    normalise' = reverse . dropWhile null . reverse . map (dropWhileEnd isSpace)

-- | One ghci session per module; outputs are split on a separator line.
runGhci :: Ctx -> Native -> String -> [Example] -> IO [String]
runGhci ctx nv mo exs = do
    let u = cRoot ctx
        m = uM u
        sep = "<<<larch-doctest-separator>>>"
        flags =
            ["--interactive", "-ignore-dot-ghci"]
                ++ filter (`notElem` ["-fdiagnostics-color=always"]) (commonFlags ctx u)
                ++ concat [["-package-id", i] | i <- uDevIds u]
                ++ ["-fdiagnostics-color=never", "-w", "-i", "-i" ++ srcDir m]
                ++ map ("-i" ++) (nvHsDirs nv)
                ++ map ("-I" ++) (nvIncludeDirs nv)
                ++ nvGhcOpts nv
                ++ nvObjects nv
                ++ map ("-L" ++) (nvLibDirs nv)
                ++ map ("-l" ++) (nvLibs nv)
        script =
            unlines $
                [ ":set prompt \"\""
                , ":set prompt-cont \"\""
                , ":load *" ++ mo
                , "import qualified System.IO"
                , "System.IO.hSetBuffering System.IO.stdout System.IO.NoBuffering"
                , "putStrLn " ++ show sep
                ]
                    ++ concat [exInputs ex ++ ["putStrLn " ++ show sep] | ex <- exs]
    (r, w) <- createPipe
    (Just inp, _, _, ph) <-
        createProcess
            (proc (tcExe (cTc ctx) "ghc") flags)
                { std_in = CreatePipe
                , std_out = UseHandle w
                , std_err = UseHandle w
                , cwd = Just (mRoot m)
                , env = Just (cEnv ctx)
                }
    hPutStr inp script
    hClose inp
    out <- hGetContents r
    _ <- evaluate (length out)
    _ <- waitForProcess ph
    let chunks = splitOn sep out
    case chunks of
        (setup : rest)
            | length rest >= length exs -> pure (map (dropWhile (== '\n')) (take (length exs) rest))
            | otherwise ->
                -- the module failed to load: every example fails with ghci's output
                pure (replicate (length exs) (setup ++ concat rest))
        [] -> pure (replicate (length exs) out)
  where
    splitOn s str = go "" str
      where
        go acc [] = [reverse acc]
        go acc rest@(c : cs)
            | (s ++ "\n") `isPrefixOf` rest = reverse acc : go "" (drop (length s + 1) rest)
            | otherwise = go (c : acc) cs
