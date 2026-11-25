{-# LANGUAGE LambdaCase #-}

{- | Git-based registries.

A registry is just a git repository (the /index/), like cargo's original
crates.io-index but pointing at source repositories instead of tarballs:

> packages/<name>.toml
>
> [[version]]
> version = "0.3.1"
> git = "https://github.com/me/foo"            # where the source lives
> rev = "4f1c...e9"                             # full commit sha (the checksum)
> dependencies = { containers = "0.7", bar = "1.2" }
> yanked = false                                # optional

Dependencies are listed in the index so resolution never needs to fetch
package sources. Index entries can only depend on the same registry or on
toolchain-bundled packages.

Which registry: @~/.larch/config.toml@

> [registry]
> default = "https://github.com/me/larch-index"   # url or a name below
>
> [registries.work]
> index = "git@github.com:corp/larch-index.git"

or @LARCH_REGISTRY=<url>@.
-}
module Larch.Registry (
    Registry (..),
    IndexEntry (..),
    resolveRegistry,
    readIndex,
    publishCmd,
) where

import Control.Monad
import Data.List (intercalate, isInfixOf, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Larch.Git
import Larch.Manifest
import Larch.Paths (larchHome)
import Larch.Term
import Larch.Toml
import Larch.Version
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath

newtype Registry = Registry {regUrl :: String}

data IndexEntry = IndexEntry
    { ieVersion :: Version
    , ieGit :: String
    , ieRev :: String
    , ieDeps :: [(String, String)]
    , ieYanked :: Bool
    }

configFile :: IO FilePath
configFile = (</> "config.toml") <$> larchHome

loadConfig :: IO Table
loadConfig = do
    f <- configFile
    e <- doesFileExist f
    if not e
        then pure M.empty
        else do
            src <- readFile f
            length src `seq` pure ()
            either (\err -> throwLarch ("failed to parse `" ++ f ++ "`\n\n" ++ err)) pure (parseToml f src)

isUrlish :: String -> Bool
isUrlish s = any (`elem` "/:") s

{- | The registry for a dependency: @Nothing@ = the default registry,
@Just r@ = a name from @[registries]@ or a url.
-}
resolveRegistry :: Maybe String -> IO Registry
resolveRegistry = \case
    Just r | isUrlish r -> pure (Registry r)
    Just name -> named name
    Nothing -> do
        env <- lookupEnv "LARCH_REGISTRY"
        case env of
            Just u | not (null u) -> pure (Registry u)
            _ -> do
                cfg <- loadConfig
                case M.lookup "registry" cfg of
                    Just (VTable r)
                        | Just (VString d) <- M.lookup "default" r ->
                            if isUrlish d then pure (Registry d) else named d
                    _ -> do
                        f <- configFile
                        throwLarch
                            ( "no registry is configured\n\n"
                                ++ "help: point larch at a git index in `"
                                ++ f
                                ++ "`:\n\n"
                                ++ "    [registry]\n"
                                ++ "    default = \"https://github.com/<you>/larch-index\"\n\n"
                                ++ "      or use a `path = ...` / `git = ...` dependency"
                            )
  where
    named n = do
        cfg <- loadConfig
        case M.lookup "registries" cfg of
            Just (VTable rs)
                | Just (VTable r) <- M.lookup n rs
                , Just (VString u) <- M.lookup "index" r ->
                    pure (Registry u)
            _ -> do
                f <- configFile
                throwLarch ("registry `" ++ n ++ "` is not defined in `" ++ f ++ "`\n\nhelp: add\n\n    [registries." ++ n ++ "]\n    index = \"<git url>\"")

------------------------------------------------------------------------------
-- Index files

indexFile :: FilePath -> String -> FilePath
indexFile dir name = dir </> "packages" </> (name ++ ".toml")

readIndex :: FilePath -> String -> IO [IndexEntry]
readIndex dir name = readIndexFile (indexFile dir name)

readIndexFile :: FilePath -> IO [IndexEntry]
readIndexFile f = do
    e <- doesFileExist f
    if not e
        then pure []
        else do
            src <- readFile f
            length src `seq` pure ()
            t <- either (\err -> throwLarch ("malformed index file `" ++ f ++ "`\n\n" ++ err)) pure (parseToml f src)
            case M.lookup "version" t of
                Nothing -> pure []
                Just (VArray vs) -> forM vs $ \case
                    VTable v -> either (\err -> throwLarch ("malformed index file `" ++ f ++ "`: " ++ err)) pure (entry v)
                    _ -> throwLarch ("malformed index file `" ++ f ++ "`: `version` must be an array of tables")
                Just _ -> throwLarch ("malformed index file `" ++ f ++ "`: `version` must be an array of tables")
  where
    entry v = do
        verS <- str "version" v
        ver <- maybe (Left ("bad version `" ++ verS ++ "`")) Right (parseVersion verS)
        git <- str "git" v
        rev <- str "rev" v
        deps <- case M.lookup "dependencies" v of
            Nothing -> Right []
            Just (VTable d) -> forM (M.toList d) $ \case
                (n, VString c) -> Right (n, c)
                (n, _) -> Left ("dependency `" ++ n ++ "` must be a version requirement string")
            Just _ -> Left "`dependencies` must be a table"
        let yanked = M.lookup "yanked" v == Just (VBool True)
        Right (IndexEntry ver git rev deps yanked)
    str k v = case M.lookup k v of
        Just (VString s) -> Right s
        _ -> Left ("missing string field `" ++ k ++ "`")

renderIndex :: [IndexEntry] -> String
renderIndex = intercalate "\n" . map one
  where
    one e =
        unlines $
            [ "[[version]]"
            , "version = " ++ renderString (showVersion (ieVersion e))
            , "git = " ++ renderString (ieGit e)
            , "rev = " ++ renderString (ieRev e)
            , "dependencies = {" ++ (if null (ieDeps e) then "" else " " ++ intercalate ", " [n ++ " = " ++ renderString c | (n, c) <- ieDeps e] ++ " ") ++ "}"
            ]
                ++ ["yanked = true" | ieYanked e]

------------------------------------------------------------------------------
-- Publishing: add an entry for HEAD of the current package's repository to a
-- local clone of the index and commit it. Pushing is left to the user.

publishCmd :: Manifest -> FilePath -> Maybe String -> Bool -> IO ()
publishCmd m indexDir0 gitOpt allowDirty = do
    indexDir <- canonicalizePath indexDir0
    isRepo <- doesPathExist (indexDir </> ".git")
    unless isRepo $
        throwLarch
            ( "`"
                ++ indexDir
                ++ "` is not a git repository\n\n"
                ++ "help: `--index` takes a local clone of your registry index (`git clone <url> <dir>`)"
            )
    forM_ (mDeps m) $ \d -> case depSource d of
        FromRegistry Nothing -> pure ()
        FromRegistry (Just _) ->
            throwLarch ("dependency `" ++ depName d ++ "` comes from another registry; that cannot be published yet")
        _ ->
            throwLarch
                ( "all dependencies must come from the registry to publish, but `"
                    ++ depName d
                    ++ "` is a path or git dependency"
                )
    let root = mRoot m
        name = mName m
        ver = showVersion (mVersion m)
    _ <-
        tryGit ["-C", root, "rev-parse", "--show-toplevel"]
            >>= maybe (throwLarch "the package must be inside a git repository to be published (the index points at a commit)") pure
    dirty <- fromMaybe "" <$> tryGit ["-C", root, "status", "--porcelain", "--", "."]
    unless (allowDirty || null dirty) $
        throwLarch
            ( show (length (lines dirty))
                ++ " files in the working directory contain changes that were not yet committed into git:\n\n"
                ++ dirty
                ++ "\n\nhelp: commit the changes, or pass `--allow-dirty` to publish HEAD anyway"
            )
    rev <- tryGit ["-C", root, "rev-parse", "HEAD"] >>= maybe (throwLarch "the repository has no commits yet") pure
    url <- case gitOpt of
        Just u -> pure u
        Nothing ->
            tryGit ["-C", root, "remote", "get-url", "origin"]
                >>= maybe (throwLarch "the repository has no `origin` remote\n\nhelp: pass `--git <url>` with the public url of the repository") pure
    when ("://" `notInfix` url && not (scp url)) $
        warn ("`" ++ url ++ "` looks like a local path; other machines will not be able to fetch it")
    onRemote <- tryGit ["-C", root, "branch", "-r", "--contains", rev]
    when (maybe True null onRemote) $
        warn ("commit " ++ take 12 rev ++ " is not on any remote branch yet; push it before others can use this release")
    let file = indexFile indexDir name
    old <- readIndexFile file
    when (any ((== mVersion m) . ieVersion) old) $
        throwLarch ("`" ++ name ++ " v" ++ ver ++ "` is already in the index\n\nhelp: bump `package.version` in " ++ manifestName)
    let e = IndexEntry (mVersion m) url rev [(depName d, depReqText d) | d <- mDeps m] False
    createDirectoryIfMissing True (takeDirectory file)
    writeFile file (renderIndex (sortOn ieVersion (e : old)))
    runGit ["-C", indexDir, "add", "--", makeRelative indexDir file]
    runGit ["-C", indexDir, "commit", "-q", "-m", "Publish " ++ name ++ " v" ++ ver]
    status "Published" (name ++ " v" ++ ver ++ " (" ++ url ++ "#" ++ take 8 rev ++ ")")
    note ("the entry is committed locally; push the index to make it public: git -C " ++ indexDir ++ " push")
  where
    notInfix a b = not (a `isInfixOf` b)
    scp u = case break (`elem` ":/") u of
        (h, ':' : _) -> not (null h)
        _ -> False
