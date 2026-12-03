-- | @larch new@ / @larch init@.
module Larch.New (
    Kind (..),
    newProject,
) where

import Control.Monad
import Data.Char (toLower, toUpper)
import Data.List (isInfixOf)
import Larch.Manifest
import Larch.Process
import Larch.Term
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process (readProcessWithExitCode)

data Kind = KBin | KLib
    deriving (Eq)

-- | @newProject isInit path name kind@
newProject :: Bool -> FilePath -> Maybe String -> Kind -> IO ()
newProject isInit path0 nameOpt kind = do
    path <- makeAbsolute path0
    let name = maybe (map normaliseChar (takeFileName (dropTrailingPathSeparator path))) id nameOpt
        normaliseChar c = if c == '_' then '-' else toLower c
    unless (validPackageName name) $
        throwLarch
            ( "invalid package name `"
                ++ name
                ++ "`\n\n"
                ++ "help: package names use lowercase letters, digits and `-`, starting with a letter;\n"
                ++ "      pass `--name <name>` to choose a different name"
            )
    exists <- doesPathExist path
    if isInit
        then do
            has <- doesFileExist (path </> manifestName)
            when has $ throwLarch "`larch init` cannot be run on existing larch packages"
        else
            when exists $
                throwLarch
                    ( "destination `"
                        ++ path
                        ++ "` already exists\n\n"
                        ++ "help: use `larch init` to initialize the directory"
                    )
    createDirectoryIfMissing True (path </> "src")
    writeFile (path </> manifestName) (manifest name)
    case kind of
        KBin -> writeIfMissing (path </> "src" </> "Main.hs") mainHs
        KLib -> do
            let modName = moduleNameFor name
            writeIfMissing (path </> "src" </> (modName ++ ".hs")) (libHs modName)
    ensureGitignore (path </> ".gitignore")
    gitInit path
    status
        "Creating"
        ((if kind == KBin then "binary (application)" else "library") ++ " `" ++ name ++ "` package")

manifest :: String -> String
manifest name =
    unlines
        [ "[package]"
        , "name = \"" ++ name ++ "\""
        , "version = \"0.1.0\""
        , "edition = \"GHC2024\""
        , ""
        , "[dependencies]"
        , ""
        , "[build]"
        , "ghc-options = [\"-Wall\"]"
        ]

mainHs :: String
mainHs =
    unlines
        [ "module Main (main) where"
        , ""
        , "main :: IO ()"
        , "main = putStrLn \"Hello, world!\""
        ]

libHs :: String -> String
libHs modName =
    unlines
        [ "module " ++ modName ++ " (add) where"
        , ""
        , "-- | Adds two numbers."
        , "--"
        , "-- >>> add 2 2"
        , "-- 4"
        , "add :: Int -> Int -> Int"
        , "add a b = a + b"
        ]

-- | @my-cool-lib@ -> @MyCoolLib@
moduleNameFor :: String -> String
moduleNameFor = concatMap cap . words . map (\c -> if c == '-' then ' ' else c)
  where
    cap (c : cs) = toUpper c : cs
    cap [] = []

writeIfMissing :: FilePath -> String -> IO ()
writeIfMissing f s = do
    e <- doesFileExist f
    unless e (writeFile f s)

ensureGitignore :: FilePath -> IO ()
ensureGitignore f = do
    e <- doesFileExist f
    old <- if e then readFile f else pure ""
    length old `seq` pure ()
    let wanted = ["/target", "/hie.yaml"]
        missing = [w | w <- wanted, not (w `isInfixOf` old)]
    unless (null missing) $
        writeFile f (old ++ (if null old || last old == '\n' then "" else "\n") ++ unlines missing)

-- | Like cargo: `git init` unless we're already inside a repository.
gitInit :: FilePath -> IO ()
gitInit dir = do
    mgit <- findExe "git"
    case mgit of
        Nothing -> pure ()
        Just git -> do
            inside <- silently git ["-C", dir, "rev-parse", "--is-inside-work-tree"]
            unless inside $ void (silently git ["init", "-q", dir])
  where
    silently git args = do
        (ec, _, _) <- readProcessWithExitCode git args ""
        pure (ec == ExitSuccess)
