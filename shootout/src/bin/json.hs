module Main where

-- JSON: parse standard input with a hand-written parser monad, then report
-- the shape of the document (values by kind, sum of integers, deepest
-- nesting) and re-serialise it compactly.

import Data.Char (isDigit, isSpace)

data Value
    = VNull
    | VBool Bool
    | VNum Int
    | VStr String
    | VArr [Value]
    | VObj [(String, Value)]

newtype Parser a = Parser (String -> Maybe (a, String))

runParser :: Parser a -> String -> Maybe (a, String)
runParser (Parser p) = p

instance Functor Parser where
    fmap f (Parser p) = Parser (\s -> case p s of
        Nothing -> Nothing
        Just (a, rest) -> Just (f a, rest))

instance Applicative Parser where
    pure a = Parser (\s -> Just (a, s))
    Parser pf <*> Parser pa = Parser (\s -> case pf s of
        Nothing -> Nothing
        Just (f, rest) -> case pa rest of
            Nothing -> Nothing
            Just (a, rest') -> Just (f a, rest'))

instance Monad Parser where
    Parser p >>= k = Parser (\s -> case p s of
        Nothing -> Nothing
        Just (a, rest) -> runParser (k a) rest)

orElse :: Parser a -> Parser a -> Parser a
orElse (Parser p) (Parser q) = Parser (\s -> case p s of
    Nothing -> q s
    r -> r)

failP :: Parser a
failP = Parser (\_ -> Nothing)

peek :: Parser Char
peek = Parser (\s -> case s of
    [] -> Nothing
    c : _ -> Just (c, s))

char :: Char -> Parser ()
char c = Parser (\s -> case s of
    x : rest | x == c -> Just ((), rest)
    _ -> Nothing)

spaces :: Parser ()
spaces = Parser (\s -> Just ((), dropWhile isSpace s))

token :: Char -> Parser ()
token c = do
    spaces
    char c

literal :: String -> a -> Parser a
literal w v = Parser (\s -> if take (length w) s == w then Just (v, drop (length w) s) else Nothing)

number :: Parser Int
number = Parser (\s -> case s of
    '-' : rest -> case span isDigit rest of
        ([], _) -> Nothing
        (ds, rest') -> Just (negate (read ds), rest')
    _ -> case span isDigit s of
        ([], _) -> Nothing
        (ds, rest) -> Just (read ds, rest))

str :: Parser String
str = do
    char '"'
    Parser (\s -> body s [])
  where
    body ('"' : rest) acc = Just (reverse acc, rest)
    body ('\\' : c : rest) acc = body rest (unescape c : acc)
    body (c : rest) acc = body rest (c : acc)
    body [] _ = Nothing
    unescape 'n' = '\n'
    unescape 't' = '\t'
    unescape c = c

sepBy :: Parser a -> Char -> Parser [a]
sepBy p sep = orElse (do
    x <- p
    xs <- many (do
        token sep
        p)
    return (x : xs)) (return [])

many :: Parser a -> Parser [a]
many p = orElse (do
    x <- p
    xs <- many p
    return (x : xs)) (return [])

value :: Parser Value
value = do
    spaces
    c <- peek
    case c of
        '{' -> do
            char '{'
            kvs <- sepBy pair ','
            token '}'
            return (VObj kvs)
        '[' -> do
            char '['
            vs <- sepBy value ','
            token ']'
            return (VArr vs)
        '"' -> fmap VStr str
        't' -> literal "true" (VBool True)
        'f' -> literal "false" (VBool False)
        'n' -> literal "null" VNull
        _ -> fmap VNum number

pair :: Parser (String, Value)
pair = do
    spaces
    k <- str
    token ':'
    v <- value
    return (k, v)

-- Kinds counted: objects, arrays, strings, numbers, other; then the sum of
-- numbers and the deepest nesting.
data Stats = Stats !Int !Int !Int !Int !Int !Int !Int

stats :: Int -> Stats -> Value -> Stats
stats d (Stats o a s n x t m) v = case v of
    VObj kvs -> foldl (stats (d + 1)) (Stats (o + 1) a s n x t (max m (d + 1))) (map snd kvs)
    VArr vs -> foldl (stats (d + 1)) (Stats o (a + 1) s n x t (max m (d + 1))) vs
    VStr _ -> Stats o a (s + 1) n x t m
    VNum i -> Stats o a s (n + 1) x (t + i) m
    _ -> Stats o a s n (x + 1) t m

render :: Value -> String -> String
render v rest = case v of
    VNull -> "null" ++ rest
    VBool b -> (if b then "true" else "false") ++ rest
    VNum i -> show i ++ rest
    VStr s -> show s ++ rest
    VArr vs -> '[' : commas render vs (']' : rest)
    VObj kvs -> '{' : commas (\(k, x) r -> show k ++ ":" ++ render x r) kvs ('}' : rest)

commas :: (a -> String -> String) -> [a] -> String -> String
commas _ [] rest = rest
commas f [x] rest = f x rest
commas f (x : xs) rest = f x (',' : commas f xs rest)

main :: IO ()
main = do
    s <- getContents
    case runParser value s of
        Nothing -> putStrLn "parse error"
        Just (v, _) -> do
            let Stats o a st n x t m = stats 0 (Stats 0 0 0 0 0 0 0) v
                out = render v ""
            putStrLn ("objects " ++ show o ++ " arrays " ++ show a ++ " strings " ++ show st ++ " numbers " ++ show n ++ " other " ++ show x)
            putStrLn ("sum " ++ show t ++ " depth " ++ show m)
            putStrLn ("compact length " ++ show (length out))
            putStrLn (take 80 out)
