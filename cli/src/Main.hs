{- | larch: a cargo/rustup-style toolchain and build tool for Haskell.

One binary, several personalities (dispatched on argv[0], like rustup):
  larch            the CLI
  larch-analyzer   language server proxy (HLS)
  ghc, ghci, ...   toolchain proxies
-}
module Main (main) where

import Control.Exception (catch)
import Control.Monad
import Data.List (intercalate)
import Larch.Analyzer
import Larch.Build
import Larch.Deps
import Larch.Doc
import Larch.Fmt
import Larch.Git (GitRef (..))
import Larch.Manifest (Manifest (..), Workspace (..), findProjectRoot, findWorkspace, loadManifest, loadWorkspace)
import Larch.New
import Larch.Proxy
import Larch.Registry (publishCmd)
import Larch.Term
import Larch.Test
import Larch.Toolchain
import Larch.Version (larchVersion)
import System.Directory (getCurrentDirectory, makeAbsolute, withCurrentDirectory)
import System.Environment
import System.Exit
import System.FilePath (makeRelative, takeFileName)

main :: IO ()
main = do
    prog <- takeFileName <$> getProgName
    args <- getArgs
    handleErrors $ case prog of
        "larch-analyzer" -> analyzerMain args
        p | p `elem` proxyNames -> runProxy p args
        _ -> larch args

handleErrors :: IO () -> IO ()
handleErrors act =
    act `catch` \(LarchError m) -> do
        errorMsg m
        exitWith (ExitFailure 101)

------------------------------------------------------------------------------
-- Argument parsing (tiny, dependency-free)

data Args = Args
    { aFlags :: [String]
    , aOpts :: [(String, String)]
    , aPos :: [String]
    , aRest :: [String]
    -- ^ everything after `--`
    }

-- | @parseArgs boolFlags valueOpts argv@
parseArgs :: [String] -> [String] -> [String] -> IO Args
parseArgs bools opts = go (Args [] [] [] [])
  where
    go a [] = pure a{aPos = reverse (aPos a)}
    go a ("--" : rest) = pure a{aPos = reverse (aPos a), aRest = rest}
    go a (x : xs)
        | x `elem` bools = go a{aFlags = x : aFlags a} xs
        | x `elem` opts = case xs of
            (v : xs') -> go a{aOpts = (x, v) : aOpts a} xs'
            [] -> throwLarch ("a value is required for '" ++ x ++ " <VALUE>' but none was supplied")
        | take 1 x == "-" && x /= "-" =
            throwLarch ("unexpected argument '" ++ x ++ "' found\n\nFor more information, try '--help'.")
        | otherwise = go a{aPos = x : aPos a} xs

has :: String -> Args -> Bool
has f = elem f . aFlags

opt :: String -> Args -> Maybe String
opt o = lookup o . aOpts

profileOf :: Args -> Profile
profileOf a = if has "--release" a || has "-r" a then Release else Dev

------------------------------------------------------------------------------

larch :: [String] -> IO ()
larch argv = case argv of
    ('+' : v) : rest -> setEnv "LARCH_TOOLCHAIN" v >> larch rest
    cmd : rest
        | cmd `elem` packageCommands
        , Just (name, rest') <- takePackage rest ->
            inPackage name (larch (cmd : rest'))
    [] -> putStr usage
    [x] | x `elem` ["-h", "--help", "help"] -> putStr usage
    [x] | x `elem` ["-V", "--version"] -> putStrLn ("larch " ++ larchVersion)
    "new" : rest -> do
        a <- parseArgs ["--lib", "--bin"] ["--name"] rest
        case aPos a of
            [p] -> newProject False p (opt "--name" a) (if has "--lib" a then KLib else KBin)
            _ -> throwLarch "usage: larch new <path> [--lib] [--name <name>]"
    "init" : rest -> do
        a <- parseArgs ["--lib", "--bin"] ["--name"] rest
        p <- case aPos a of
            [] -> getCurrentDirectory
            [p] -> pure p
            _ -> throwLarch "usage: larch init [path] [--lib] [--name <name>]"
        newProject True p (opt "--name" a) (if has "--lib" a then KLib else KBin)
    "build" : rest -> parseArgs ["--release", "-r"] [] rest >>= perMember . buildCmd . profileOf
    "b" : rest -> larch ("build" : rest)
    "check" : rest -> parseArgs [] [] rest >> perMember checkCmd
    "c" : rest -> larch ("check" : rest)
    "run" : rest -> do
        let (ours, theirs) = break (== "--") rest
        a <- parseArgs ["--release", "-r"] ["--bin"] ours
        onePackage (runCmd (profileOf a) (opt "--bin" a) (aPos a ++ drop 1 theirs))
    "r" : rest -> larch ("run" : rest)
    "clean" : rest -> parseArgs [] [] rest >> cleanCmd
    "test" : rest -> do
        let (ours, theirs) = break (== "--") rest
        a <- parseArgs ["--doc", "--no-run", "--release", "-r"] ["--test"] ours
        perMember . testCmd $
            TestOpts
                { toSuite = opt "--test" a
                , toDocOnly = has "--doc" a
                , toNoRun = has "--no-run" a
                , toRelease = profileOf a == Release
                , toFilter = aPos a ++ drop 1 theirs
                }
    "t" : rest -> larch ("test" : rest)
    "fmt" : rest -> do
        let (ours, theirs) = break (== "--") rest
        a <- parseArgs ["--check"] [] ours
        perMember (fmtCmd (has "--check" a) (drop 1 theirs))
    "doc" : rest -> do
        a <- parseArgs ["--open", "--no-deps"] [] rest
        perMember (docCmd (has "--open" a) (has "--no-deps" a))
    "d" : rest -> larch ("doc" : rest)
    "repl" : rest -> do
        let (ours, theirs) = break (== "--") rest
        a <- parseArgs [] ["--bin"] ours
        onePackage (replCmd (opt "--bin" a) (drop 1 theirs))
    "add" : rest -> onePackage $ do
        a <- parseArgs ["--dev", "--build"] ["--path", "--git", "--branch", "--tag", "--rev", "--registry"] rest
        kind <- depKind a
        let ref = case (opt "--branch" a, opt "--tag" a, opt "--rev" a) of
                (Just b, _, _) -> Branch b
                (_, Just t, _) -> Tag t
                (_, _, Just r) -> Rev r
                _ -> DefaultBranch
            src = case (opt "--path" a, opt "--git" a) of
                (Just p, _) -> AddPath p
                (_, Just g) -> AddGit g ref
                _ -> AddRegistry (opt "--registry" a)
        case aPos a of
            [] | Just _ <- opt "--path" a -> addCmd kind Nothing src
            [] -> throwLarch addUsage
            specs -> case src of
                AddRegistry _ -> mapM_ (\s -> addCmd kind (Just s) src) specs
                _ | [s] <- specs -> addCmd kind (Just s) src
                _ -> throwLarch "only one package can be added with `--path` or `--git`"
    "remove" : rest -> onePackage $ do
        a <- parseArgs ["--dev", "--build"] [] rest
        when (null (aPos a)) $ throwLarch "usage: larch remove <name>... [--dev | --build]"
        kind <- depKind a
        removeCmd kind (aPos a)
    "rm" : rest -> larch ("remove" : rest)
    "update" : rest -> parseArgs [] [] rest >>= perMember . updateCmd . aPos
    "tree" : rest -> parseArgs [] [] rest >> perMember treeCmd
    "publish" : rest -> onePackage $ do
        a <- parseArgs ["--allow-dirty"] ["--index", "--git"] rest
        idx <- maybe (throwLarch "usage: larch publish --index <local clone of the registry index> [--git <url>] [--allow-dirty]") pure (opt "--index" a)
        m <- getCurrentDirectory >>= findProjectRoot >>= loadManifest
        publishCmd m idx (opt "--git" a) (has "--allow-dirty" a)
    "toolchain" : rest -> toolchainCmd rest
    "component" : rest -> componentCmd rest
    ["self", "install"] -> selfInstall
    ["analyzer-flags", f] -> analyzerFlags f
    ["analyzer-deps", f] -> analyzerDeps f
    cmd : _ ->
        throwLarch ("no such command: `" ++ cmd ++ "`\n\nhelp: view all commands with `larch --help`")

-- | Commands that act on a package, and so accept @-p/--package <name>@.
packageCommands :: [String]
packageCommands =
    ["build", "b", "check", "c", "run", "r", "test", "t", "fmt", "doc", "d", "repl", "add", "remove", "rm", "update", "tree", "publish"]

-- | Take @-p NAME@ / @--package NAME@ out of the arguments (before @--@).
takePackage :: [String] -> Maybe (String, [String])
takePackage args =
    let (ours, theirs) = break (== "--") args
        go acc (f : v : xs) | f `elem` ["-p", "--package"] = Just (v, reverse acc ++ xs)
        go acc (x : xs) = go (x : acc) xs
        go _ [] = Nothing
     in fmap (++ theirs) <$> go [] ours

{- | Run a command in the workspace member called @name@ (from the workspace
root or from inside any member), like cargo's @-p@.
-}
inPackage :: String -> IO () -> IO ()
inPackage name act = do
    root <- getCurrentDirectory >>= findProjectRoot
    ws <- loadWorkspace root >>= maybe (findWorkspace root) (pure . Just)
    case ws of
        Nothing -> do
            m <- loadManifest root
            if mName m == name
                then act
                else throwLarch ("package `" ++ name ++ "` not found: `" ++ root ++ "` is the package `" ++ mName m ++ "` and is not in a workspace")
        Just w -> do
            named <- forM (wMembers w) $ \d -> (\m -> (mName m, d)) <$> loadManifest d
            case lookup name named of
                Just d -> withCurrentDirectory d act
                Nothing ->
                    throwLarch
                        ( "package `"
                            ++ name
                            ++ "` is not a member of the workspace at `"
                            ++ wRoot w
                            ++ "`\n\nhelp: members: "
                            ++ unwords (map fst named)
                        )

-- | At a virtual workspace root, run a per-package command in every member.
perMember :: IO () -> IO ()
perMember act = do
    root <- getCurrentDirectory >>= findProjectRoot
    loadWorkspace root >>= \case
        Nothing -> act
        Just w -> forM_ (wMembers w) (`withCurrentDirectory` act)

-- | Commands about one package need to run inside a member.
onePackage :: IO () -> IO ()
onePackage act = do
    root <- getCurrentDirectory >>= findProjectRoot
    loadWorkspace root >>= \case
        Nothing -> act
        Just w ->
            throwLarch
                ( "this command needs a package, but `"
                    ++ root
                    ++ "` is a workspace root\n\nhelp: pick a member with `-p <name>`, or run it inside one: "
                    ++ unwords (map (makeRelative root) (wMembers w))
                )

toolchainCmd :: [String] -> IO ()
toolchainCmd argv = case argv of
    "install" : specs@(_ : _) -> mapM_ installToolchain specs
    "uninstall" : specs@(_ : _) -> mapM_ uninstallToolchain specs
    ["list"] -> do
        tcs <- installedToolchains
        cwd <- getCurrentDirectory
        active <- (Just <$> resolveActive Nothing cwd) `catch` \(LarchError _) -> pure Nothing
        s <- loadSettings
        when (null tcs) $ putStrLn "no installed toolchains"
        forM_ tcs $ \tc -> do
            hasHls <- hlsInstalled tc
            let tags =
                    ["default" | sDefault s == Just (tcVersion tc)]
                        ++ ["active" | fmap (\(v, _, _) -> v) active == Just (tcVersion tc)]
                        ++ ["hls" | hasHls]
            putStrLn (tcName tc ++ concatMap (\t -> " (" ++ t ++ ")") tags)
    ["list", "--available"] -> do
        forM_ availableVersions $ \v ->
            putStrLn (v ++ concat [" (" ++ c ++ ")" | (c, cv) <- channels, cv == v])
    ["default"] -> do
        s <- loadSettings
        putStrLn (maybe "no default toolchain" id (sDefault s))
    ["default", spec] -> do
        v <- either throwLarch pure (resolveVersion spec)
        tc <- installToolchain v
        s <- loadSettings
        saveSettings s{sDefault = Just v}
        status "Default" ("toolchain set to " ++ tcName tc)
    ["show"] -> do
        cwd <- getCurrentDirectory
        (v, src, _) <- resolveActive Nothing cwd
        plat <- either throwLarch pure currentPlatform
        putStrLn (toolchainName v plat ++ " (" ++ describeSource src ++ ")")
    ["override", "set", spec] -> do
        v <- either throwLarch pure (resolveVersion spec)
        _ <- installToolchain v
        dir <- getCurrentDirectory >>= makeAbsolute
        s <- loadSettings
        saveSettings s{sOverrides = (dir, v) : filter ((/= dir) . fst) (sOverrides s)}
        status "Override" ("toolchain for '" ++ dir ++ "' set to " ++ v)
    ["override", "unset"] -> do
        dir <- getCurrentDirectory >>= makeAbsolute
        s <- loadSettings
        saveSettings s{sOverrides = filter ((/= dir) . fst) (sOverrides s)}
        status "Override" ("removed for '" ++ dir ++ "'")
    _ -> putStr toolchainUsage >> exitWith (ExitFailure 1)

componentCmd :: [String] -> IO ()
componentCmd argv = case argv of
    "add" : rest -> onePackage $ do
        a <- parseArgs [] ["--toolchain"] rest
        cwd <- getCurrentDirectory
        tc <- activeToolchain (opt "--toolchain" a) cwd
        forM_ (aPos a) $ \c -> case c of
            "hls" -> do
                already <- hlsInstalled tc
                if already then status "Unchanged" ("hls is already installed for " ++ tcName tc) else installHls tc
            other -> throwLarch ("unknown component `" ++ other ++ "`; available components: hls")
    ["list"] -> do
        cwd <- getCurrentDirectory
        tc <- activeToolchain Nothing cwd
        h <- hlsInstalled tc
        putStrLn ("hls" ++ (if h then " (installed)" else ""))
    _ -> putStrLn "usage: larch component <add|list> [hls] [--toolchain <version>]" >> exitWith (ExitFailure 1)

usage :: String
usage =
    unlines
        [ "larch " ++ larchVersion ++ " - Haskell's package manager and toolchain"
        , ""
        , "Usage: larch [+toolchain] <command> [options]"
        , ""
        , "Commands:"
        , row "new <path>" "Create a new package (--lib for a library)"
        , row "init [path]" "Create a new package in an existing directory"
        , row "build, b" "Compile the current package (--release)"
        , row "check, c" "Typecheck without generating code (fast)"
        , row "run, r" "Build and run a binary (--bin <name>, -- <args>)"
        , row "test, t" "Run tests/ suites and doctests ([filter], --test <name>, --doc)"
        , row "fmt" "Format the package with fourmolu (--check)"
        , row "doc, d" "Build HTML docs with haddock (--open, --no-deps)"
        , row "repl" "Start ghci with the package loaded (--bin <name>)"
        , row "clean" "Remove the target directory (shared by a workspace)"
        , row "add <dep>" "Add a dependency (name[@ver], --path, --git, --dev, --build)"
        , row "remove <dep>" "Remove a dependency"
        , row "update [dep]" "Update locked dependencies to their newest versions"
        , row "tree" "Show the dependency graph"
        , row "publish" "Add this package's HEAD to a registry index (--index <dir>)"
        , row "toolchain" "Install and manage GHC toolchains"
        , row "component" "Add toolchain components (hls)"
        , row "self install" "Install larch and its proxies into ~/.larch/bin"
        , ""
        , "In a workspace root ([workspace] members = [...]), build/check/test/fmt/doc/tree/update"
        , "run for every member; all members share the root target/. `-p <name>` (--package)"
        , "selects one member for any package command, from the root or inside another member."
        , ""
        , "Proxies in ~/.larch/bin: " ++ intercalate ", " proxyNames ++ ", larch-analyzer"
        , "See also: larch toolchain --help"
        ]
  where
    row c d = "    " ++ c ++ replicate (16 - length c) ' ' ++ d

depKind :: Args -> IO DepKind
depKind a = case (has "--dev" a, has "--build" a) of
    (True, True) -> throwLarch "`--dev` and `--build` cannot be used together"
    (True, _) -> pure DevDep
    (_, True) -> pure BuildDep
    _ -> pure NormalDep

addUsage :: String
addUsage =
    unlines
        [ "usage: larch add <name>[@<version>]...          from the registry (or the toolchain)"
        , "       larch add [name] --path <dir>            a local package"
        , "       larch add <name> --git <url> [--branch <b> | --tag <t> | --rev <r>]"
        , ""
        , "options: --dev (dev-dependencies: tests, repl), --build (build-dependencies: Build.hs; toolchain packages only),\n         --registry <name|url>"
        ]

toolchainUsage :: String
toolchainUsage =
    unlines
        [ "Usage: larch toolchain <command>"
        , ""
        , "    install <version|channel>...   Install toolchains (e.g. 9.12.4, recommended, latest)"
        , "    uninstall <version>...         Remove toolchains"
        , "    list [--available]             List installed (or installable) toolchains"
        , "    default [version]              Show or set the default toolchain"
        , "    show                           Show the active toolchain and why"
        , "    override set <version>         Pin a toolchain for the current directory"
        , "    override unset                 Remove the directory pin"
        , ""
        , "Projects can also pin a toolchain with larch-toolchain.toml:"
        , ""
        , "    [toolchain]"
        , "    ghc = \"9.12.4\""
        , "    components = [\"hls\"]"
        ]
