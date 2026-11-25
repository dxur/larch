{- | Versions and version requirements.

Haskell follows the PVP, where the *major* version is the first two
components (@A.B@). So larch's default (caret) requirement keeps @A.B@
fixed:

> "2.1"     ==  ^2.1     ==  >=2.1 && <2.2
> "2.1.4"   ==  ^2.1.4   ==  >=2.1.4 && <2.2
> "2"       ==  ^2       ==  >=2 && <3
> ">=1.2, <2"            ==  explicit conjunction
> "=2.1.4"               ==  exactly that version
> "*"                    ==  anything
-}
module Larch.Version (
    Version (..),
    parseVersion,
    showVersion,
    Constraint,
    parseConstraint,
    satisfies,
    anyVersion,
    larchVersion,
) where

import Data.Char (isDigit, isSpace)
import Data.List (intercalate)

newtype Version = Version [Int]
    deriving (Eq, Ord)

instance Show Version where
    show = showVersion

showVersion :: Version -> String
showVersion (Version xs) = intercalate "." (map show xs)

parseVersion :: String -> Maybe Version
parseVersion s
    | not (null parts) && all ok parts = Just (Version (map read parts))
    | otherwise = Nothing
  where
    parts = splitOn '.' (strip s)
    ok p = not (null p) && all isDigit p

data Op = OpEq | OpGe | OpGt | OpLe | OpLt

newtype Constraint = Constraint [(Op, Version)]

parseConstraint :: String -> Either String Constraint
parseConstraint s
    | strip s == "*" = Right (Constraint [])
    | otherwise = Constraint . concat <$> mapM (one . strip) (splitOn ',' s)
  where
    one p = case p of
        '>' : '=' : r -> single OpGe r
        '<' : '=' : r -> single OpLe r
        '>' : r -> single OpGt r
        '<' : r -> single OpLt r
        '=' : r -> single OpEq r
        '^' : r -> caret r
        c : _ | isDigit c -> caret p
        _ -> bad p
    single op r = (\v -> [(op, v)]) <$> ver r
    caret r = do
        v@(Version xs) <- ver r
        pure [(OpGe, v), (OpLt, bump xs)]
    bump [a] = Version [a + 1]
    bump (a : b : _) = Version [a, b + 1]
    bump [] = Version [0]
    ver r = maybe (bad r) Right (parseVersion r)
    bad :: String -> Either String a
    bad r = Left ("invalid version requirement `" ++ strip r ++ "` in `" ++ s ++ "`")

-- | The version of larch itself.
larchVersion :: String
larchVersion = "0.1.0"

anyVersion :: Constraint
anyVersion = Constraint []

satisfies :: Version -> Constraint -> Bool
satisfies v (Constraint cs) = all ok cs
  where
    ok (op, w) = case op of
        OpEq -> v == w
        OpGe -> v >= w
        OpGt -> v > w
        OpLe -> v <= w
        OpLt -> v < w

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, []) -> [a]
    (a, _ : rest) -> a : splitOn c rest

strip :: String -> String
strip = f . f where f = reverse . dropWhile isSpace
