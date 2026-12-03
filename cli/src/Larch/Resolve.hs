{-# LANGUAGE LambdaCase #-}

{- | Dependency resolution and @larch.lock@.

Every package name appears at most once in a build (GHC can't usefully mix
two versions of a library in one program). Sources:

* toolchain: packages bundled with GHC (base, containers, text, ...); fixed
  by the toolchain and cannot be replaced.
* path: a local larch package.
* git: a larch package in a git repository (branch/tag/rev), pinned to a
  commit in the lock file.
* registry: a git index of versions (see "Larch.Registry").

The solver is a straightforward backtracking search that prefers locked
versions, then the newest. Registry entries carry their dependencies, so
solving needs only the index; sources are fetched for the final choice.
-}
module Larch.Resolve (
    PkgInfo (..),
    globalPackages,
    PkgSource (..),
    Node (..),
    Graph (..),
    LockMode (..),
    resolveGraph,
    sourceLabel,
    isToolchain,
    lockName,
    lockDir,
    latestRegistryVersion,
) where

import Control.Monad
import Data.IORef
import Data.List (intercalate, isPrefixOf, sort, sortBy)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Ord (Down (..), comparing)
import Larch.Git
import Larch.Manifest
import Larch.Process
import Larch.Registry
import Larch.Term
import Larch.Toml
import Larch.Toolchain (Toolchain (..), tcExe, tcLibDir)
import Larch.Version
import System.Directory
import System.FilePath

------------------------------------------------------------------------------
-- Toolchain packages

data PkgInfo = PkgInfo
    { piName :: String
    , piVersion :: Version
    , piId :: String
    }

globalPackages :: Toolchain -> Env -> IO [PkgInfo]
globalPackages tc env = do
    out <-
        readOrFail
            (Just env)
            (tcExe tc "ghc-pkg")
            ["--global-package-db", tcLibDir tc </> "package.conf.d", "field", "*", "name,version,id", "--global"]
    pure (parse (lines out))
  where
    parse ls = case dropWhile (not . isField "name") ls of
        [] -> []
        (n : rest) ->
            let (fields, more) = span (not . isField "name") rest
                get k = fromMaybe "" (lookup k [(takeWhile (/= ':') l, val l) | l <- fields])
             in case parseVersion (get "version") of
                    Just v -> PkgInfo (val n) v (get "id") : parse more
                    Nothing -> parse more
    isField k l = (k ++ ":") `isPrefixOf` l
    val = unwords . words . drop 1 . dropWhile (/= ':')

------------------------------------------------------------------------------
-- Results

data PkgSource
    = SRoot
    | -- | installed package id
      SToolchain String
    | SPath FilePath
    | -- | url, requested ref, commit
      SGit String GitRef String
    | -- | index url, source repository, commit
      SRegistry String String String
    deriving (Eq, Show)

isToolchain :: PkgSource -> Bool
isToolchain = \case SToolchain _ -> True; _ -> False

-- | Lock file @source@ (none for the root and path packages, like cargo).
sourceId :: PkgSource -> Maybe String
sourceId = \case
    SGit url ref sha -> Just ("git+" ++ url ++ refQuery ref ++ "#" ++ sha)
    SRegistry idx _ _ -> Just ("registry+" ++ idx)
    _ -> Nothing

-- | Suffix for status lines (@Compiling foo v1.0.0 (...)@).
sourceLabel :: PkgSource -> String
sourceLabel = \case
    SRoot -> ""
    SToolchain _ -> " (toolchain)"
    SPath p -> " (" ++ p ++ ")"
    SGit url _ sha -> " (" ++ url ++ "#" ++ take 8 sha ++ ")"
    SRegistry{} -> ""

data Node = Node
    { nName :: String
    , nVersion :: Version
    , nSource :: PkgSource
    , nManifest :: Maybe Manifest
    -- ^ Nothing for toolchain packages
    , nDeps :: [String]
    -- ^ direct dependencies (names; all present in 'gNodes')
    , nDevDeps :: [String]
    -- ^ dev-dependencies (root only; used by tests)
    }

data Graph = Graph
    { gRoot :: Node
    , gNodes :: M.Map String Node
    -- ^ every package in the build, including the root
    , gToolchain :: [PkgInfo]
    }

data LockMode = UseLock | UnlockAll | Unlock [String]

lockName :: FilePath
lockName = "larch.lock"

{- | Where a package's lock lives: workspace members share one lock at the
workspace root (like Cargo); a lone package keeps its own.
-}
lockDir :: FilePath -> IO FilePath
lockDir root = maybe root wRoot <$> findWorkspace root

------------------------------------------------------------------------------
-- Lock file

data LockEntry = LockEntry
    { leName :: String
    , leVersion :: String
    , leSource :: Maybe String
    , leRev :: Maybe String
    , leDeps :: [String]
    }
    deriving (Eq)

{- | The lock file: the GHC version it was resolved with, and the packages.

Toolchain-bundled packages are not listed (they are fixed by the toolchain,
like Rust's std is not in Cargo.lock); recording the GHC version is what
pins them, and lets larch warn when a different toolchain is used.
-}
data Lock = Lock
    { lGhc :: Maybe String
    , lEntries :: [LockEntry]
    }

readLock :: FilePath -> IO Lock
readLock root = do
    f <- (</> lockName) <$> lockDir root
    e <- doesFileExist f
    if not e
        then pure (Lock Nothing [])
        else do
            src <- readFile f
            length src `seq` pure ()
            case parseToml f src of
                Left err -> do
                    warn ("ignoring malformed `" ++ lockName ++ "`: " ++ takeWhile (/= '\n') err)
                    pure (Lock Nothing [])
                Right t ->
                    pure $
                        Lock
                            (case M.lookup "toolchain" t of Just (VTable tt) | Just (VString g) <- M.lookup "ghc" tt -> Just g; _ -> Nothing)
                            [le | Just (VArray ps) <- [M.lookup "package" t], VTable p <- ps, Just le <- [entry p]]
  where
    entry p = do
        VString n <- M.lookup "name" p
        VString v <- M.lookup "version" p
        let s k = case M.lookup k p of Just (VString x) -> Just x; _ -> Nothing
            ds = case M.lookup "dependencies" p of Just (VArray xs) -> [x | VString x <- xs]; _ -> []
        pure (LockEntry n v (s "source") (s "rev") ds)

renderLock :: Lock -> String
renderLock (Lock ghc es) =
    unlines
        [ "# This file is automatically generated by larch."
        , "# It is not intended for manual editing."
        , "version = 1"
        ]
        ++ concat [unlines ["", "[toolchain]", "ghc = " ++ renderString g] | Just g <- [ghc]]
        ++ concatMap one es
  where
    one e =
        unlines $
            [ ""
            , "[[package]]"
            , "name = " ++ renderString (leName e)
            , "version = " ++ renderString (leVersion e)
            ]
                ++ ["source = " ++ renderString s | Just s <- [leSource e]]
                ++ ["rev = " ++ renderString r | Just r <- [leRev e]]
                ++ ["dependencies = [" ++ intercalate ", " (map renderString (leDeps e)) ++ "]" | not (null (leDeps e))]

------------------------------------------------------------------------------
-- Solver

data Spec
    = SpecToolchain
    | SpecPath FilePath
    | SpecGit String GitRef
    | SpecRegistry String
    deriving (Eq)

showSpec :: Spec -> String
showSpec = \case
    SpecToolchain -> "the toolchain"
    SpecPath p -> "`" ++ p ++ "`"
    SpecGit u r -> "`" ++ u ++ "` (" ++ describeRef r ++ ")"
    SpecRegistry u -> "registry `" ++ u ++ "`"

data Req = Req
    { rName :: String
    , rReqText :: String
    , rReq :: Constraint
    , rSpec :: Spec
    , rFrom :: String
    }

data Cand = Cand
    { cVersion :: Version
    , cSource :: PkgSource
    , cManifest :: Maybe Manifest
    , cReqs :: [Req]
    }

data St = St
    { sTc :: Toolchain
    , sTcPkgs :: [PkgInfo]
    , sRootName :: String
    , sLock :: M.Map String LockEntry
    , sIndexes :: IORef (M.Map String (FilePath, Bool))
    , sGit :: IORef (M.Map (String, GitRef) (Version, PkgSource, Manifest))
    }

tcNames :: St -> [String]
tcNames = map piName . sTcPkgs

-- | Requirements declared by a manifest.
depReqs :: St -> Manifest -> IO [Req]
depReqs st m = reqsFor st m (mDeps m)

reqsFor :: St -> Manifest -> [Dep] -> IO [Req]
reqsFor st m deps = forM deps $ \d -> do
    let n = depName d
        from = mName m ++ " v" ++ showVersion (mVersion m)
    spec <-
        if n `elem` tcNames st
            then case depSource d of
                FromRegistry Nothing -> pure SpecToolchain
                _ ->
                    throwLarch
                        ( "`"
                            ++ from
                            ++ "` depends on `"
                            ++ n
                            ++ "` from a path/git/named registry, but `"
                            ++ n
                            ++ "` is bundled with the toolchain (ghc "
                            ++ tcVersion (sTc st)
                            ++ ") and cannot be replaced"
                        )
            else case depSource d of
                FromPath p -> do
                    ok <- doesFileExist (p </> manifestName)
                    unless ok $
                        throwLarch
                            ( "failed to load path dependency `"
                                ++ n
                                ++ "` of `"
                                ++ from
                                ++ "`\n\n"
                                ++ "`"
                                ++ (p </> manifestName)
                                ++ "` does not exist"
                            )
                    SpecPath <$> canonicalizePath p
                FromGit u r -> pure (SpecGit u r)
                FromRegistry r -> SpecRegistry . regUrl <$> resolveRegistry r
    pure (Req n (depReqText d) (depReq d) spec from)

solve :: St -> M.Map String (Spec, Cand, String) -> [Req] -> IO (Either String (M.Map String (Spec, Cand, String)))
solve _ ch [] = pure (Right ch)
solve st ch (r : rs)
    | rName r == sRootName st =
        throwLarch ("cyclic package dependency: `" ++ rFrom r ++ "` depends on the root package `" ++ rName r ++ "`")
    | otherwise = case M.lookup (rName r) ch of
        Just (sp, c, by)
            | sp /= rSpec r ->
                pure . Left $
                    "package `"
                        ++ rName r
                        ++ "` is required from two different sources:\n"
                        ++ "  "
                        ++ showSpec sp
                        ++ " (by `"
                        ++ by
                        ++ "`)\n"
                        ++ "  "
                        ++ showSpec (rSpec r)
                        ++ " (by `"
                        ++ rFrom r
                        ++ "`)"
            | not (satisfies (cVersion c) (rReq r)) ->
                pure . Left $
                    "failed to select a version for `"
                        ++ rName r
                        ++ "`:\n"
                        ++ "  `"
                        ++ rFrom r
                        ++ "` requires `"
                        ++ rName r
                        ++ " = \""
                        ++ rReqText r
                        ++ "\"`\n"
                        ++ "  but `"
                        ++ rName r
                        ++ " v"
                        ++ showVersion (cVersion c)
                        ++ "` was selected (required by `"
                        ++ by
                        ++ "`)"
            | otherwise -> solve st ch rs
        Nothing -> do
            cands <- candidates st r
            if null cands then Left <$> noCandidates st r else go cands Nothing
  where
    go [] err = pure (Left (fromMaybe "no candidates" err))
    go (c : cs) err = do
        res <- solve st (M.insert (rName r) (rSpec r, c, rFrom r) ch) (rs ++ cReqs c)
        case res of
            Right x -> pure (Right x)
            Left e -> go cs (Just (fromMaybe e err))

candidates :: St -> Req -> IO [Cand]
candidates st r = case rSpec r of
    SpecToolchain ->
        pure
            [ Cand (piVersion p) (SToolchain (piId p)) Nothing []
            | p <- sTcPkgs st
            , piName p == rName r
            , satisfies (piVersion p) (rReq r)
            ]
    SpecPath p -> do
        m <- loadManifest p
        unless (mName m == rName r) $
            throwLarch ("`" ++ p ++ "` contains package `" ++ mName m ++ "`, but `" ++ rFrom r ++ "` expects `" ++ rName r ++ "`")
        reqs <- depReqs st m
        pure [Cand (mVersion m) (SPath p) (Just m) reqs | satisfies (mVersion m) (rReq r)]
    SpecGit url ref -> do
        (v, src, m) <- gitPackage st (rName r) url ref
        reqs <- depReqs st m
        pure [Cand v src (Just m) reqs | satisfies v (rReq r)]
    SpecRegistry url -> do
        es <- registryEntries st url (rName r) (rReq r)
        let locked = [leVersion e | Just e <- [M.lookup (rName r) (sLock st)], leSource e == Just ("registry+" ++ url)]
            isLocked e = showVersion (ieVersion e) `elem` locked
            ok = [e | e <- es, satisfies (ieVersion e) (rReq r), not (ieYanked e) || isLocked e]
            ordered = sortBy (comparing (\e -> (not (isLocked e), Down (ieVersion e)))) ok
        forM ordered $ \e -> do
            let from = rName r ++ " v" ++ showVersion (ieVersion e)
            reqs <- forM (ieDeps e) $ \(n, t) -> do
                c <- either (\err -> throwLarch ("index entry `" ++ from ++ "`: " ++ err)) pure (parseConstraint t)
                let spec = if n `elem` tcNames st then SpecToolchain else SpecRegistry url
                pure (Req n t c spec from)
            pure (Cand (ieVersion e) (SRegistry url (ieGit e) (ieRev e)) Nothing reqs)

noCandidates :: St -> Req -> IO String
noCandidates st r = case rSpec r of
    SpecToolchain ->
        pure $
            "failed to select a version for `"
                ++ rName r
                ++ "`\n"
                ++ "  required by `"
                ++ rFrom r
                ++ "`: "
                ++ rReqText r
                ++ "\n"
                ++ "  bundled with ghc "
                ++ tcVersion (sTc st)
                ++ ": "
                ++ unwords [showVersion (piVersion p) | p <- sTcPkgs st, piName p == rName r]
                ++ "\n\nhelp: toolchain packages can only change with the toolchain (`larch toolchain list --available`)"
    SpecPath p -> do
        m <- loadManifest p
        pure (mismatch (mVersion m) ("`" ++ p ++ "`"))
    SpecGit url ref -> do
        (v, _, _) <- gitPackage st (rName r) url ref
        pure (mismatch v ("`" ++ url ++ "` (" ++ describeRef ref ++ ")"))
    SpecRegistry url -> do
        es <- registryEntries st url (rName r) (rReq r)
        pure $
            if null es
                then
                    "no matching package named `"
                        ++ rName r
                        ++ "` found\n"
                        ++ "  location searched: registry `"
                        ++ url
                        ++ "`\n"
                        ++ "  required by `"
                        ++ rFrom r
                        ++ "`"
                else
                    "failed to select a version for the requirement `"
                        ++ rName r
                        ++ " = \""
                        ++ rReqText r
                        ++ "\"`\n"
                        ++ "  candidate versions found which didn't match: "
                        ++ intercalate ", " [showVersion (ieVersion e) ++ (if ieYanked e then " (yanked)" else "") | e <- reverse (sortBy (comparing ieVersion) es)]
                        ++ "\n  location searched: registry `"
                        ++ url
                        ++ "`\n"
                        ++ "  required by `"
                        ++ rFrom r
                        ++ "`"
  where
    mismatch v loc =
        "failed to select a version for `"
            ++ rName r
            ++ "`\n"
            ++ "  `"
            ++ rFrom r
            ++ "` requires `"
            ++ rReqText r
            ++ "`, but "
            ++ loc
            ++ " has version "
            ++ showVersion v

{- | Index entries for a package. The index is refreshed (once per run) when
the package isn't pinned by the lock file, or when nothing matches.
-}
registryEntries :: St -> String -> String -> Constraint -> IO [IndexEntry]
registryEntries st url name req = do
    let pinned = case M.lookup name (sLock st) of
            Just e -> leSource e == Just ("registry+" ++ url)
            Nothing -> False
    (dir, _) <- indexDir st url (not pinned)
    es <- readIndex dir name
    if any (\e -> satisfies (ieVersion e) req) es
        then pure es
        else do
            (dir', fetched) <- indexDir st url True
            if fetched then readIndex dir' name else pure es

indexDir :: St -> String -> Bool -> IO (FilePath, Bool)
indexDir st url wantFresh = do
    memo <- readIORef (sIndexes st)
    case M.lookup url memo of
        Just (dir, True) -> pure (dir, False)
        Just (dir, False) | not wantFresh -> pure (dir, False)
        _ -> do
            (dir, fetched) <- syncIndex url wantFresh
            modifyIORef' (sIndexes st) (M.insert url (dir, fetched))
            pure (dir, fetched)

{- | Fetch (if needed) and inspect a git dependency. A commit pinned in the
lock file is reused without touching the network.
-}
gitPackage :: St -> String -> String -> GitRef -> IO (Version, PkgSource, Manifest)
gitPackage st name url ref = do
    memo <- readIORef (sGit st)
    case M.lookup (url, ref) memo of
        Just x -> pure x
        Nothing -> do
            let pre = "git+" ++ url ++ refQuery ref ++ "#"
                lockedSha = do
                    e <- M.lookup name (sLock st)
                    s <- leSource e
                    guard (pre `isPrefixOf` s)
                    pure (drop (length pre) s)
            (db, fresh) <- gitDb url
            fromLock <- maybe (pure Nothing) (revParse db . Rev) lockedSha
            sha <- case fromLock of
                Just s -> pure s
                Nothing -> do
                    -- revisions are immutable; branches/tags need a fetch unless we just cloned
                    known <- case ref of
                        Rev _ -> revParse db ref
                        _ | fresh -> revParse db ref
                        _ -> pure Nothing
                    case known of
                        Just s -> pure s
                        Nothing -> do
                            unless fresh (fetchDb url db)
                            r1 <- revParse db ref
                            r2 <- case (r1, ref) of
                                (Nothing, Rev x) -> fetchRev url db x >> revParse db ref
                                _ -> pure r1
                            maybe (throwLarch ("failed to find " ++ describeRef ref ++ " in git repository `" ++ url ++ "`")) pure r2
            m <- sourceManifest url db sha name
            let x = (mVersion m, SGit url ref sha, m)
            modifyIORef' (sGit st) (M.insert (url, ref) x)
            pure x

{- | Check out @sha@ and load the manifest of package @name@ in it (searching
a few levels deep, so packages can live in monorepos).
-}
sourceManifest :: String -> FilePath -> String -> String -> IO Manifest
sourceManifest url db sha name = do
    top <- checkoutRev url db sha
    found <- search (3 :: Int) top
    case found of
        (d : _) -> loadManifestQuiet d
        [] ->
            throwLarch
                ("could not find a package named `" ++ name ++ "` in git repository `" ++ url ++ "` at " ++ take 12 sha)
  where
    search depth dir = do
        here <- peekPackageName dir
        if here == Just name
            then pure [dir]
            else
                if depth == 0
                    then pure []
                    else do
                        es <- sort <$> listDirectory dir
                        subs <- filterM (\e -> doesDirectoryExist (dir </> e)) [e | e <- es, take 1 e /= ".", e /= "target"]
                        concat <$> mapM (search (depth - 1) . (dir </>)) subs

registryManifest :: String -> Version -> String -> String -> IO Manifest
registryManifest name ver gitUrl rev = do
    (db, fresh) <- gitDb gitUrl
    known <- revParse db (Rev rev)
    sha <- case known of
        Just s -> pure s
        Nothing -> do
            unless fresh (fetchDb gitUrl db)
            r1 <- revParse db (Rev rev)
            r2 <- maybe (fetchRev gitUrl db rev >> revParse db (Rev rev)) (pure . Just) r1
            maybe (throwLarch ("`" ++ name ++ " v" ++ showVersion ver ++ "`: commit " ++ rev ++ " not found in `" ++ gitUrl ++ "`")) pure r2
    m <- sourceManifest gitUrl db sha name
    unless (mVersion m == ver) $
        throwLarch
            ( "the registry entry for `"
                ++ name
                ++ " v"
                ++ showVersion ver
                ++ "` points at commit "
                ++ take 12 sha
                ++ ", whose "
                ++ manifestName
                ++ " says version "
                ++ showVersion (mVersion m)
            )
    pure m

------------------------------------------------------------------------------

resolveGraph :: Toolchain -> Env -> Manifest -> LockMode -> IO Graph
resolveGraph tc env root mode = do
    tcPkgs <- globalPackages tc env
    oldLock <- lEntries <$> readLockAndCheck tc (mRoot root)
    let keep e = case mode of
            UseLock -> True
            UnlockAll -> False
            Unlock ns -> leName e `notElem` ns
    st <-
        St tc tcPkgs (mName root) (M.fromList [(leName e, e) | e <- oldLock, keep e])
            <$> newIORef M.empty
            <*> newIORef M.empty
    rootReqs <- depReqs st root
    devReqs <- reqsFor st root [d | d <- mDevDeps root, depName d `notElem` map depName (mDeps root)]
    chosen <- solve st M.empty (rootReqs ++ devReqs) >>= either throwLarch pure
    nodes <- forM (M.toList chosen) $ \(n, (_, c, _)) -> do
        m <- case (cManifest c, cSource c) of
            (Just m, _) -> pure (Just m)
            (Nothing, SRegistry _ gitUrl rev) -> Just <$> registryManifest n (cVersion c) gitUrl rev
            _ -> pure Nothing
        pure (n, Node n (cVersion c) (cSource c) m (map rName (cReqs c)) [])
    let rootNode = Node (mName root) (mVersion root) SRoot (Just root) (map rName rootReqs) (map rName devReqs)
        g = Graph rootNode (M.insert (mName root) rootNode (M.fromList nodes)) tcPkgs
    writeLock (mRoot root) (tcVersion tc) oldLock g
    pure g

-- | Read the lock, warning if it was resolved with a different GHC.
readLockAndCheck :: Toolchain -> FilePath -> IO Lock
readLockAndCheck tc root = do
    l <- readLock root
    case lGhc l of
        Just g
            | g /= tcVersion tc ->
                warn
                    ( "`" ++ lockName ++ "` was resolved with ghc " ++ g ++ ", but ghc " ++ tcVersion tc ++ " is active;\n"
                        ++ "         toolchain packages (base, containers, text, ...) may differ from what was locked\n"
                        ++ "help: pin the toolchain with `larch-toolchain.toml` ([toolchain] ghc = \"" ++ g ++ "\"),\n"
                        ++ "      or keep ghc " ++ tcVersion tc ++ " (the lock file now records it)"
                    )
        _ -> pure ()
    pure l

{- | Write the lock for @g@. In a workspace the lock holds every member's
graph: we replace only the part reachable from this member and keep the rest.
-}
writeLock :: FilePath -> String -> [LockEntry] -> Graph -> IO ()
writeLock root ghcVer old g = do
    ws <- findWorkspace root
    others <- case ws of
        Nothing -> pure []
        Just w -> filter (/= nName (gRoot g)) . catMaybes <$> mapM peekPackageName (wMembers w)
    let nodes = gRoot g : [n | n <- M.elems (gNodes g), nSource n /= SRoot, not (isToolchain (nSource n))]
        ownDeps n = sort [d | d <- nDeps n ++ nDevDeps n, Just x <- [M.lookup d (gNodes g)], not (isToolchain (nSource x))]
        entry n =
            LockEntry
                (nName n)
                (showVersion (nVersion n))
                (sourceId (nSource n))
                (case nSource n of SRegistry _ _ r -> Just r; _ -> Nothing)
                (ownDeps n)
        new = map entry nodes
        newNames = map leName new
        kept = [e | e <- old, leName e `elem` reachable old others, leName e `notElem` newNames]
        final = case ws of
            Nothing -> new
            Just _ -> sortBy (comparing leName) (new ++ kept)
        mine = reachable old [nName (gRoot g)]
        oldM = M.fromList [(leName e, e) | e <- old, leName e /= nName (gRoot g), leName e `elem` mine]
        newM = M.fromList [(leName e, e) | e <- drop 1 new]
        added = M.elems (M.difference newM oldM)
        removed = M.elems (M.difference oldM newM)
        changed = [(o, n) | (o, n) <- M.elems (M.intersectionWith (,) oldM newM), leVersion o /= leVersion n || leSource o /= leSource n]
    unless (null added && null changed) $
        status "Locking" (show (length added + length changed) ++ " package" ++ (if length added + length changed == 1 then "" else "s"))
    forM_ added $ \e -> status "Adding" (leName e ++ " v" ++ leVersion e)
    forM_ changed $ \(o, n) ->
        status "Updating" (leName o ++ " v" ++ leVersion o ++ " -> v" ++ leVersion n ++ (if leVersion o == leVersion n then " (" ++ shortSrc n ++ ")" else ""))
    forM_ removed $ \e -> status "Removing" (leName e ++ " v" ++ leVersion e)
    oldGhc <- lGhc <$> readLock root
    dir <- lockDir root
    when (final /= old || oldGhc /= Just ghcVer) $
        writeFile (dir </> lockName) (renderLock (Lock (Just ghcVer) final))
  where
    shortSrc e = maybe "" (\s -> reverse (take 8 (reverse s))) (leSource e)

-- | Names reachable from the given packages through locked dependencies.
reachable :: [LockEntry] -> [String] -> [String]
reachable es = go []
  where
    deps = M.fromList [(leName e, leDeps e) | e <- es]
    go seen [] = seen
    go seen (n : rest)
        | n `elem` seen || not (M.member n deps) = go seen rest
        | otherwise = go (n : seen) (M.findWithDefault [] n deps ++ rest)

-- | Newest non-yanked version of a registry package (for @larch add@).
latestRegistryVersion :: Maybe String -> String -> IO (Maybe Version)
latestRegistryVersion reg name = do
    url <- regUrl <$> resolveRegistry reg
    (dir, _) <- syncIndex url True
    es <- readIndex dir name
    pure (listToMaybe (sortBy (comparing Down) [ieVersion e | e <- es, not (ieYanked e)]))
