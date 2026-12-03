{-# LANGUAGE LambdaCase #-}

{- | @larch.toml@: the package manifest.

> [package]
> name = "hello"
> version = "0.1.0"
> edition = "GHC2024"        # Haskell2010 | GHC2021 | GHC2024
>
> [dependencies]
> containers = "0.7"         # PVP caret, see Larch.Version
> text = { version = "2.1" }
> mylib = { path = "../mylib" }
> other = { git = "https://github.com/me/other", tag = "v1.0" }   # or branch/rev
> work = { version = "1", registry = "work" }   # a named registry from config
>
> [dev-dependencies]          # tests only
>
> [build-dependencies]        # Build.hs only (toolchain packages for now)
>
> [build]
> extensions = ["OverloadedStrings"]
> ghc-options = ["-Wall"]
> c-sources = ["cbits/*.c"]   # compiled into the library
> include-dirs = ["include"]
> extra-libraries = ["z"]     # system libraries to link (-lz)
> extra-lib-dirs = []
> cc-options = ["-O2"]
>
> [[bin]]                    # optional; binaries are auto-discovered
> name = "tool"
> path = "src/bin/tool.hs"

A /virtual workspace/ is a @larch.toml@ with only a @[workspace]@ table. Its
members share one @target/@ directory at the workspace root:

> [workspace]
> members = ["cli", "compiler/frontend"]
-}
module Larch.Manifest (
    Manifest (..),
    Dep (..),
    DepSource (..),
    BinDecl (..),
    Compiler (..),
    manifestName,
    loadManifest,
    loadManifestQuiet,
    peekPackageName,
    findProjectRoot,
    Workspace (..),
    loadWorkspace,
    findWorkspace,
    targetDir,
    validPackageName,
    editions,
) where

import Control.Monad (forM, unless, when)
import Data.Char (isAsciiLower, isDigit)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, fromMaybe)
import Larch.Git (GitRef (..))
import Larch.Paths (findUpwards)
import Larch.Term
import Larch.Toml
import Larch.Version
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath

manifestName :: FilePath
manifestName = "larch.toml"

data Manifest = Manifest
    { mRoot :: FilePath
    , mName :: String
    , mVersion :: Version
    , mEdition :: String
    , mDeps :: [Dep]
    , mDevDeps :: [Dep]
    , mBuildDeps :: [Dep]
    , mExtensions :: [String]
    , mGhcOptions :: [String]
    , mCSources :: [FilePath]
    -- ^ relative to the root; may use @*@ in the file name
    , mIncludeDirs :: [FilePath]
    , mExtraLibs :: [String]
    , mExtraLibDirs :: [FilePath]
    , mCcOptions :: [String]
    , mBins :: [BinDecl]
    , mCompiler :: Compiler
    }

{- | Which compiler builds the package: GHC (the default), or lhc, the larch
Haskell compiler (@compiler = "lhc"@ in @[package]@).
-}
data Compiler = Ghc | Lhc
    deriving (Eq, Show)

data Dep = Dep
    { depName :: String
    , depReqText :: String
    , depReq :: Constraint
    , depSource :: DepSource
    }

data DepSource
    = {- | the default registry, or a named/url one (toolchain-bundled packages
      also use this form)
      -}
      FromRegistry (Maybe String)
    | -- | absolute (but not canonicalised) path
      FromPath FilePath
    | FromGit String GitRef

data BinDecl = BinDecl
    { binDeclName :: String
    , binDeclPath :: FilePath
    }

editions :: [String]
editions = ["Haskell2010", "GHC2021", "GHC2024"]

validPackageName :: String -> Bool
validPackageName n@(c : _) =
    isAsciiLower c
        && all (\x -> isAsciiLower x || isDigit x || x == '-') n
        && last n /= '-'
        && not (any (\w -> all isDigit w) (words (map (\x -> if x == '-' then ' ' else x) n)))
validPackageName [] = False

findProjectRoot :: FilePath -> IO FilePath
findProjectRoot dir = do
    r <- findUpwards manifestName dir
    case r of
        Just root -> pure root
        Nothing ->
            throwLarch ("could not find `" ++ manifestName ++ "` in `" ++ dir ++ "` or any parent directory")

-- Workspaces -----------------------------------------------------------------

-- | A virtual workspace: a manifest with @[workspace]@ and no @[package]@.
data Workspace = Workspace
    { wRoot :: FilePath
    -- ^ canonical
    , wMembers :: [FilePath]
    -- ^ canonical package roots
    }

-- | The workspace whose manifest is in @dir@, if that manifest is one.
loadWorkspace :: FilePath -> IO (Maybe Workspace)
loadWorkspace dir = do
    let f = dir </> manifestName
    e <- doesFileExist f
    if not e
        then pure Nothing
        else do
            src <- readFile f
            length src `seq` pure ()
            t <- either (\err -> throwLarch ("failed to parse manifest at `" ++ f ++ "`\n\n" ++ err)) pure (parseToml f src)
            case M.lookup "workspace" t of
                Just w | not (M.member "package" t) -> do
                    members <- either (\err -> throwLarch ("failed to parse manifest at `" ++ f ++ "`\n\n" ++ err)) pure (wsMembers w)
                    root <- canonicalizePath dir
                    paths <- forM members $ \m -> do
                        ok <- doesFileExist (root </> m </> manifestName)
                        unless ok $ throwLarch ("workspace member `" ++ m ++ "` has no " ++ manifestName ++ "\n\n  --> " ++ f)
                        canonicalizePath (root </> m)
                    pure (Just (Workspace root paths))
                _ -> pure Nothing
  where
    wsMembers = \case
        VTable w -> do
            mapM_ (\k -> unless (k == "members") (Left ("unknown key `workspace." ++ k ++ "`"))) (M.keys w)
            fromMaybe [] <$> optStrList "workspace.members" "members" w
        v -> Left ("`workspace` must be a table, found " ++ typeName v)

{- | The workspace a package (or workspace root) belongs to: the nearest
enclosing workspace that lists it as a member.
-}
findWorkspace :: FilePath -> IO (Maybe Workspace)
findWorkspace dir0 = do
    root <- canonicalizePath dir0
    let go dir = do
            mw <- loadWorkspace dir
            case mw of
                Just w | root == wRoot w || root `elem` wMembers w -> pure (Just w)
                _ -> let up = takeDirectory dir in if up == dir then pure Nothing else go up
    go root

-- | Build output directory: the workspace's @target/@, or the package's own.
targetDir :: FilePath -> IO FilePath
targetDir root = maybe (root </> "target") ((</> "target") . wRoot) <$> findWorkspace root

loadManifest :: FilePath -> IO Manifest
loadManifest = loadManifest' True

{- | For dependencies fetched from git/registries: no warnings about their
manifests (like cargo, which caps lints for non-local packages).
-}
loadManifestQuiet :: FilePath -> IO Manifest
loadManifestQuiet = loadManifest' False

{- | Just @package.name@, without validating the rest (used to find a package
inside a git repository).
-}
peekPackageName :: FilePath -> IO (Maybe String)
peekPackageName dir = do
    let f = dir </> manifestName
    e <- doesFileExist f
    if not e
        then pure Nothing
        else do
            src <- readFile f
            length src `seq` pure ()
            pure $ case parseToml f src of
                Right t
                    | Just (VTable p) <- M.lookup "package" t
                    , Just (VString n) <- M.lookup "name" p ->
                        Just n
                _ -> Nothing

loadManifest' :: Bool -> FilePath -> IO Manifest
loadManifest' loud root = do
    let path = root </> manifestName
    exists <- doesFileExist path
    unless exists $ throwLarch ("manifest not found: " ++ path)
    src <- readFile path
    length src `seq` pure ()
    case parseToml path src of
        Left e -> throwLarch ("failed to parse manifest at `" ++ path ++ "`\n\n" ++ e)
        Right t -> case fromTable root t of
            Left e -> throwLarch ("failed to parse manifest at `" ++ path ++ "`\n\n" ++ e)
            Right (m, warnings) -> do
                when loud (mapM_ warn warnings)
                pure m

------------------------------------------------------------------------------

type P = Either String

fromTable :: FilePath -> Table -> P (Manifest, [String])
fromTable root top = do
    pkg <-
        tableAt "package" top
            >>= maybe
                ( Left
                    ( if M.member "workspace" top
                        then "this is a workspace manifest (`[workspace]`, no `[package]`): it is not a package itself; run this inside one of its members"
                        else "missing required section `[package]`"
                    )
                )
                Right
    name <- reqStr "package.name" "name" pkg
    unless (validPackageName name) $
        Left
            ( "invalid package name `"
                ++ name
                ++ "`: use lowercase letters, digits and `-`, "
                ++ "starting with a letter (e.g. `my-package`)"
            )
    verS <- reqStr "package.version" "version" pkg
    ver <- maybe (Left ("invalid `package.version` `" ++ verS ++ "` (expected e.g. \"0.1.0\")")) Right (parseVersion verS)
    edition <- maybe "GHC2024" id <$> optStr "package.edition" "edition" pkg
    unless (edition `elem` editions) $
        Left ("unknown edition `" ++ edition ++ "`; expected one of: " ++ unwords editions)
    compiler <-
        optStr "package.compiler" "compiler" pkg >>= \case
            Nothing -> pure Ghc
            Just "ghc" -> pure Ghc
            Just "lhc" -> pure Lhc
            Just c -> Left ("unknown compiler `" ++ c ++ "`; expected `ghc` or `lhc`")
    deps <- depsAt root "dependencies" top
    devDeps <- depsAt root "dev-dependencies" top
    buildDeps <- depsAt root "build-dependencies" top
    buildT <- maybe M.empty id <$> tableAt "build" top
    exts <- maybe [] id <$> optStrList "build.extensions" "extensions" buildT
    opts <- maybe [] id <$> optStrList "build.ghc-options" "ghc-options" buildT
    let list k = fromMaybe [] <$> optStrList ("build." ++ k) k buildT
    csrc <- list "c-sources"
    incl <- list "include-dirs"
    libs <- list "extra-libraries"
    libDirs <- list "extra-lib-dirs"
    ccOpts <- list "cc-options"
    when (compiler == Lhc && not (null deps && null devDeps && null buildDeps)) $
        Left "lhc packages cannot have dependencies yet (lhc compiles the core library and the package itself)"
    bins <- case M.lookup "bin" top of
        Nothing -> pure []
        Just (VArray vs) -> forM vs $ \case
            VTable b -> BinDecl <$> reqStr "bin.name" "name" b <*> reqStr "bin.path" "path" b
            v -> Left ("`[[bin]]` entries must be tables, found " ++ typeName v)
        Just v -> Left ("`bin` must be an array of tables (`[[bin]]`), found " ++ typeName v)
    let warnings =
            unused "" top ["package", "dependencies", "dev-dependencies", "build-dependencies", "build", "bin", "workspace", "profile"]
                ++ unused "package." pkg ["name", "version", "edition", "compiler", "description", "license", "authors", "repository", "homepage", "readme", "keywords", "categories"]
                ++ unused "build." buildT ["extensions", "ghc-options", "c-sources", "include-dirs", "extra-libraries", "extra-lib-dirs", "cc-options"]
                ++ ["`[workspace]` next to `[package]` is not supported yet (only virtual workspaces); ignoring it" | M.member "workspace" top]
    pure
        ( Manifest
            { mRoot = root
            , mName = name
            , mVersion = ver
            , mEdition = edition
            , mDeps = deps
            , mDevDeps = devDeps
            , mBuildDeps = buildDeps
            , mExtensions = exts
            , mGhcOptions = opts
            , mCSources = csrc
            , mIncludeDirs = incl
            , mExtraLibs = libs
            , mExtraLibDirs = libDirs
            , mCcOptions = ccOpts
            , mBins = bins
            , mCompiler = compiler
            }
        , warnings
        )
  where
    unused prefix t known = ["unused manifest key: " ++ prefix ++ k | k <- M.keys t, k `notElem` known]

tableAt :: String -> Table -> P (Maybe Table)
tableAt k t = case M.lookup k t of
    Nothing -> Right Nothing
    Just (VTable x) -> Right (Just x)
    Just v -> Left ("`" ++ k ++ "` must be a table, found " ++ typeName v)

reqStr :: String -> String -> Table -> P String
reqStr full k t = optStr full k t >>= maybe (Left ("missing required field `" ++ full ++ "`")) Right

optStr :: String -> String -> Table -> P (Maybe String)
optStr full k t = case M.lookup k t of
    Nothing -> Right Nothing
    Just (VString s) -> Right (Just s)
    Just v -> Left ("`" ++ full ++ "` must be a string, found " ++ typeName v)

optStrList :: String -> String -> Table -> P (Maybe [String])
optStrList full k t = case M.lookup k t of
    Nothing -> Right Nothing
    Just (VArray vs) -> Just <$> mapM str vs
    Just v -> Left ("`" ++ full ++ "` must be an array of strings, found " ++ typeName v)
  where
    str (VString s) = Right s
    str v = Left ("`" ++ full ++ "` must contain only strings, found " ++ typeName v)

depsAt :: FilePath -> String -> Table -> P [Dep]
depsAt root section top = do
    t <- fromMaybe M.empty <$> tableAt section top
    forM (M.toList t) $ \(name, v) -> do
        let where_ = section ++ "." ++ name
            fld k = where_ ++ "." ++ k
        (reqText, src) <- case v of
            VString s -> Right (s, FromRegistry Nothing)
            VTable d -> do
                let known = ["version", "path", "git", "branch", "tag", "rev", "registry"]
                case [k | k <- M.keys d, k `notElem` known] of
                    (k : _) -> Left ("`" ++ where_ ++ "`: unknown key `" ++ k ++ "`")
                    [] -> pure ()
                ver <- optStr (fld "version") "version" d
                path <- optStr (fld "path") "path" d
                git <- optStr (fld "git") "git" d
                reg <- optStr (fld "registry") "registry" d
                refs <-
                    catMaybes
                        <$> sequence
                            [ fmap Branch <$> optStr (fld "branch") "branch" d
                            , fmap Tag <$> optStr (fld "tag") "tag" d
                            , fmap Rev <$> optStr (fld "rev") "rev" d
                            ]
                let noRefs what = unless (null refs) (Left ("`" ++ where_ ++ "`: `branch`, `tag` and `rev` only apply to git dependencies" ++ what))
                src <- case (path, git) of
                    (Just _, Just _) -> Left ("`" ++ where_ ++ "`: only one of `path` or `git` is allowed")
                    (Just p, Nothing) -> do
                        noRefs ""
                        unless (reg == Nothing) (Left ("`" ++ where_ ++ "`: `registry` cannot be combined with `path`"))
                        pure (FromPath (normalise (root </> p)))
                    (Nothing, Just g) -> do
                        unless (reg == Nothing) (Left ("`" ++ where_ ++ "`: `registry` cannot be combined with `git`"))
                        ref <- case refs of
                            [] -> Right DefaultBranch
                            [r] -> Right r
                            _ -> Left ("`" ++ where_ ++ "`: only one of `branch`, `tag` or `rev` is allowed")
                        pure (FromGit (gitUrl g) ref)
                    (Nothing, Nothing) -> noRefs "" >> pure (FromRegistry reg)
                Right (fromMaybe "*" ver, src)
            _ -> Left ("`" ++ where_ ++ "` must be a version string or a table, found " ++ typeName v)
        req <- either (\e -> Left ("`" ++ where_ ++ "`: " ++ e)) Right (parseConstraint reqText)
        pure (Dep name reqText req src)
  where
    -- Local repositories may be given relative to the manifest.
    gitUrl g
        | "://" `isInfixOf` g = g
        | scpLike g = g
        | otherwise = normalise (root </> g)
    scpLike g = case break (`elem` ":/") g of
        (h, ':' : _) -> not (null h)
        _ -> False
