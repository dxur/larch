{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}

{- | Git plumbing for git dependencies and git registries, laid out like cargo:

> ~/.larch/git/db/<repo>-<hash>/                bare mirror of a repository
> ~/.larch/git/checkouts/<repo>-<hash>/<rev12>/  immutable source tree of a commit
> ~/.larch/registry/index/<repo>-<hash>/        working clone of a registry index

We shell out to the user's @git@ (so credentials, ssh config, proxies, ...
just work), the same trade-off cargo offers with @net.git-fetch-with-cli@.
-}
module Larch.Git (
    GitRef (..),
    refQuery,
    describeRef,
    gitDb,
    fetchDb,
    fetchRev,
    revParse,
    checkoutRev,
    syncIndex,
    runGit,
    tryGit,
) where

import Control.Monad
import Data.Char (isAlphaNum, isSpace)
import Data.IORef
import Data.List (dropWhileEnd, isSuffixOf)
import Larch.Hash
import Larch.Paths
import Larch.Process
import Larch.Term
import System.Directory
import System.Exit
import System.FilePath
import System.IO.Unsafe (unsafePerformIO)
import System.Process

data GitRef = DefaultBranch | Branch String | Tag String | Rev String
    deriving (Eq, Ord, Show)

-- | How a ref appears in lock file sources: @git+<url>?tag=v1#<sha>@.
refQuery :: GitRef -> String
refQuery = \case
    DefaultBranch -> ""
    Branch b -> "?branch=" ++ b
    Tag t -> "?tag=" ++ t
    Rev r -> "?rev=" ++ r

describeRef :: GitRef -> String
describeRef = \case
    DefaultBranch -> "the default branch"
    Branch b -> "branch `" ++ b ++ "`"
    Tag t -> "tag `" ++ t ++ "`"
    Rev r -> "revision `" ++ r ++ "`"

gitExe :: IO FilePath
gitExe = requireExe "git" "fetch git dependencies and registries"

gitEnv :: IO Env
gitEnv = modifyEnv [("GIT_TERMINAL_PROMPT", const "0")]

runGit :: [String] -> IO ()
runGit args = do
    g <- gitExe
    e <- gitEnv
    runOrFail (Just e) g args

-- | Run git, returning trimmed stdout on success.
tryGit :: [String] -> IO (Maybe String)
tryGit args = do
    g <- gitExe
    e <- gitEnv
    (ec, out, _) <- readCreateProcessWithExitCode (proc g args){env = Just e} ""
    pure (if ec == ExitSuccess then Just (trim out) else Nothing)
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | Directory name for a url: readable prefix + hash of the full url.
urlSlug :: String -> String
urlSlug url = (if null clean then "repo" else clean) ++ "-" ++ shortHash url
  where
    lastSeg = reverse . takeWhile (`notElem` "/:") . reverse . dropWhileEnd (== '/') $ url
    base = if ".git" `isSuffixOf` lastSeg then take (length lastSeg - 4) lastSeg else lastSeg
    clean = map (\c -> if isAlphaNum c || c `elem` "-_." then c else '_') base

{- | The bare mirror for @url@, cloned on first use. Returns whether it was
fetched just now (so callers can avoid fetching twice).
-}
gitDb :: String -> IO (FilePath, Bool)
gitDb url = do
    home <- larchHome
    let dir = home </> "git" </> "db" </> urlSlug url
    ok <- doesFileExist (dir </> "HEAD")
    if ok
        then pure (dir, False)
        else do
            removePathForcibly dir
            createDirectoryIfMissing True dir
            runGit ["init", "-q", "--bare", dir]
            fetchDb url dir
            pure (dir, True)

fetchDb :: String -> FilePath -> IO ()
fetchDb url dir = do
    status "Updating" ("git repository `" ++ url ++ "`")
    runGit
        [ "-C"
        , dir
        , "fetch"
        , "-q"
        , "--force"
        , "--tags"
        , url
        , "+refs/heads/*:refs/heads/*"
        , "+HEAD:refs/larch/HEAD"
        ]

-- | Fetch a commit that may not be reachable from any branch (best effort).
fetchRev :: String -> FilePath -> String -> IO ()
fetchRev url dir rev = void (tryGit ["-C", dir, "fetch", "-q", url, rev])

-- | Resolve a ref to a full commit sha inside a bare mirror.
revParse :: FilePath -> GitRef -> IO (Maybe String)
revParse dir ref = tryGit ["-C", dir, "rev-parse", "--verify", "-q", spec ++ "^{commit}"]
  where
    spec = case ref of
        DefaultBranch -> "refs/larch/HEAD"
        Branch b -> "refs/heads/" ++ b
        Tag t -> "refs/tags/" ++ t
        Rev r -> r

{- | An immutable checkout of @sha@ (extracted with @git archive@: no .git dir,
no shared index file, safe to read concurrently).
-}
checkoutRev :: String -> FilePath -> String -> IO FilePath
checkoutRev url db sha = do
    home <- larchHome
    let dir = home </> "git" </> "checkouts" </> urlSlug url </> take 12 sha
        marker = dir </> ".larch-ok"
    ok <- doesFileExist marker
    unless ok $ do
        tar <- requireExe "tar" "unpack git checkouts"
        let tmp = dir ++ ".partial"
            tarball = dir ++ ".tar"
        removePathForcibly tmp
        removePathForcibly dir
        createDirectoryIfMissing True tmp
        runGit ["-C", db, "archive", "--format=tar", "-o", tarball, sha]
        runOrFail Nothing tar ["-xf", tarball, "-C", tmp]
        removeFile tarball
        writeFile (tmp </> ".larch-ok") sha
        renameDirectory tmp dir
    pure dir

{- | Indexes already refreshed by this process: one fetch per index per run,
no matter how many commands (e.g. @larch add@ then re-locking) ask.
-}
{-# NOINLINE refreshedIndexes #-}
refreshedIndexes :: IORef [String]
refreshedIndexes = unsafePerformIO (newIORef [])

{- | Working clone of a registry index. Clones when missing; fetches when
@update@ (unless already refreshed in this run). Returns whether the index
is fresh as of this run.
-}
syncIndex :: String -> Bool -> IO (FilePath, Bool)
syncIndex url update = do
    home <- larchHome
    let dir = home </> "registry" </> "index" </> urlSlug url
    cloned <- doesDirectoryExist (dir </> ".git")
    done <- elem url <$> readIORef refreshedIndexes
    fresh <-
        if
            | cloned && done -> pure True
            | not cloned -> do
                status "Updating" ("registry `" ++ url ++ "`")
                removePathForcibly dir
                createDirectoryIfMissing True (takeDirectory dir)
                runGit ["clone", "-q", url, dir]
                pure True
            | update -> do
                status "Updating" ("registry `" ++ url ++ "`")
                runGit ["-C", dir, "fetch", "-q", "--force", "origin", "HEAD"]
                runGit ["-C", dir, "reset", "-q", "--hard", "FETCH_HEAD"]
                pure True
            | otherwise -> pure False
    when fresh $ modifyIORef' refreshedIndexes (url :)
    pure (dir, fresh)
