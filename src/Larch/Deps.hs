{- | @larch add@, @larch remove@, @larch update@.

The manifest is edited as text (one line per dependency) so comments and
formatting survive; the result is re-parsed and the lock file updated, and
the edit is rolled back if resolution fails.
-}
module Larch.Deps (
    AddSource (..),
    DepKind (..),
    addCmd,
    removeCmd,
    updateCmd,
) where

import Control.Exception (SomeException, throwIO, try)
import Control.Monad
import Data.Char (isSpace)
import Data.List (findIndex, isPrefixOf, sort)
import Larch.Git (GitRef (..))
import Larch.Manifest
import Larch.Resolve
import Larch.Term
import Larch.Toml (renderString)
import Larch.Toolchain
import Larch.Version
import System.Directory
import System.FilePath

data AddSource
    = AddRegistry (Maybe String)
    | AddPath FilePath
    | AddGit String GitRef

-- | Which manifest section a dependency goes into.
data DepKind = NormalDep | DevDep | BuildDep
    deriving (Eq)

sectionFor :: DepKind -> String
sectionFor NormalDep = "dependencies"
sectionFor DevDep = "dev-dependencies"
sectionFor BuildDep = "build-dependencies"

{- | @addCmd section spec source@; @spec@ is @name@ or @name\@version@ (may be
empty for @--path@, where the name comes from the target manifest).
-}
addCmd :: DepKind -> Maybe String -> AddSource -> IO ()
addCmd kind spec src = do
    root <- getCurrentDirectory >>= findProjectRoot
    m <- loadManifest root
    tc <- activeToolchain Nothing root
    env <- toolEnv tc
    let section = sectionFor kind
        (name0, verOpt) = case spec of
            Nothing -> ("", Nothing)
            Just s -> case break (== '@') s of
                (n, '@' : v) -> (n, Just v)
                (n, _) -> (n, Nothing)
    forM_ verOpt $ \v -> either throwLarch (const (pure ())) (parseConstraint v)
    -- Build scripts can only use toolchain packages for now (see Larch.Build).
    when (kind == BuildDep) $ do
        tcPkgs <- globalPackages tc env
        let bundled = [piName p | p <- tcPkgs]
            notToolchain =
                throwLarch
                    ( "`" ++ name0 ++ "` cannot be a build-dependency: build scripts can only use packages bundled with the toolchain for now\n\n"
                        ++ "help: bundled packages: "
                        ++ unwords (filter (`notElem` ["base", "directory", "filepath", "process"]) (uniq (sort bundled)))
                    )
        case src of
            AddRegistry Nothing -> unless (name0 `elem` bundled) notToolchain
            _ -> notToolchain
        when (name0 `elem` ["base", "directory", "filepath", "process"]) $
            note ("`" ++ name0 ++ "` is always available to Build.hs; adding it anyway")
    (name, value, shownVer) <- case src of
        AddPath p0 -> do
            let p = if isAbsolute p0 then p0 else normalise (makeRelative root (root </> p0))
            dm <- loadManifest (root </> p)
            let n = if null name0 then mName dm else name0
            unless (n == mName dm) $
                throwLarch ("`" ++ p ++ "` contains package `" ++ mName dm ++ "`, not `" ++ n ++ "`")
            pure (n, inline ([("path", p)] ++ [("version", v) | Just v <- [verOpt]]), showVersion (mVersion dm))
        AddGit url ref -> do
            when (null name0) $ throwLarch "`larch add --git` needs a package name: larch add <name> --git <url>"
            let refKV = case ref of
                    DefaultBranch -> []
                    Branch b -> [("branch", b)]
                    Tag t -> [("tag", t)]
                    Rev r -> [("rev", r)]
            pure (name0, inline ([("git", url)] ++ refKV ++ [("version", v) | Just v <- [verOpt]]), "")
        AddRegistry reg -> do
            when (null name0) $ throwLarch "usage: larch add <name>[@<version>]"
            tcPkgs <- globalPackages tc env
            ver <- case verOpt of
                Just v -> pure v
                Nothing -> case [piVersion p | p <- tcPkgs, piName p == name0] of
                    (v : _) -> pure (pvpMajor v)
                    [] ->
                        latestRegistryVersion reg name0
                            >>= maybe (throwLarch ("could not find `" ++ name0 ++ "` in the registry")) (pure . showVersion)
            let value = case reg of
                    Nothing -> renderString ver
                    Just r -> inline [("version", ver), ("registry", r)]
            pure (name0, value, ver)
    when (name == mName m) $ throwLarch ("cannot add `" ++ name ++ "` as a dependency to itself")
    let file = root </> manifestName
    old <- readFile file
    length old `seq` pure ()
    let (new, _) = editSection section name (Just value) old
    writeFile file new
    status "Adding" (name ++ (if null shownVer then "" else " v" ++ shownVer) ++ " to " ++ section)
    relock root old

removeCmd :: DepKind -> [String] -> IO ()
removeCmd kind names = do
    root <- getCurrentDirectory >>= findProjectRoot
    let file = root </> manifestName
        section = sectionFor kind
    old <- readFile file
    length old `seq` pure ()
    new <-
        foldM
            ( \src n -> case editSection section n Nothing src of
                (src', True) -> status "Removing" (n ++ " from " ++ section) >> pure src'
                (_, False) -> throwLarch ("the dependency `" ++ n ++ "` could not be found in `" ++ section ++ "`")
            )
            old
            names
    writeFile file new
    relock root old

updateCmd :: [String] -> IO ()
updateCmd names = do
    root <- getCurrentDirectory >>= findProjectRoot
    m <- loadManifest root
    tc <- activeToolchain Nothing root
    env <- toolEnv tc
    void (resolveGraph tc env m (if null names then UnlockAll else Unlock names))

-- | Re-resolve after a manifest edit; restore the old manifest on failure.
relock :: FilePath -> String -> IO ()
relock root old = do
    r <- try $ do
        m <- loadManifest root
        tc <- activeToolchain Nothing root
        env <- toolEnv tc
        void (resolveGraph tc env m UseLock)
    case r of
        Right () -> pure ()
        Left (e :: SomeException) -> do
            writeFile (root </> manifestName) old
            throwIO e

uniq :: [String] -> [String]
uniq = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

pvpMajor :: Version -> String
pvpMajor (Version xs) = showVersion (Version (take 2 xs))

inline :: [(String, String)] -> String
inline kvs = "{ " ++ concatMapSep [k ++ " = " ++ renderString v | (k, v) <- kvs] ++ " }"
  where
    concatMapSep = foldr1 (\a b -> a ++ ", " ++ b)

{- | Set (@Just@) or delete (@Nothing@) @key@ in a @[section]@, textually.
Returns whether anything changed.
-}
editSection :: String -> String -> Maybe String -> String -> (String, Bool)
editSection section key mval src =
    case findIndex isOurHeader ls of
        Nothing -> case mval of
            Nothing -> (src, False)
            Just v ->
                let sep = if null src || last src == '\n' then "" else "\n"
                 in (src ++ sep ++ "\n[" ++ section ++ "]\n" ++ key ++ " = " ++ v ++ "\n", True)
        Just i ->
            let (before, rest) = splitAt (i + 1) ls
                (body, after) = break isHeader rest
             in case break isKey body of
                    (pre, _ : post) ->
                        (unlines (before ++ pre ++ maybe [] (\v -> [key ++ " = " ++ v]) mval ++ post ++ after), True)
                    _ -> case mval of
                        Nothing -> (src, False)
                        Just v ->
                            let (blanks, content) = span (all isSpace) (reverse body)
                             in (unlines (before ++ reverse content ++ [key ++ " = " ++ v] ++ reverse blanks ++ after), True)
  where
    ls = lines src
    strip = dropWhile isSpace . reverse . dropWhile isSpace . reverse
    isHeader l = "[" `isPrefixOf` strip l
    isOurHeader l =
        let s = strip l
         in isHeader l && not ("[[" `isPrefixOf` s) && strip (takeWhile (/= ']') (drop 1 s)) == section
    isKey l =
        let s = strip l
         in not ("#" `isPrefixOf` s) && '=' `elem` s && filter (/= '"') (strip (takeWhile (/= '=') s)) == key
