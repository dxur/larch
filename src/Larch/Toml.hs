{-# LANGUAGE LambdaCase #-}

{- | A TOML 1.0 reader built only on GHC's bundled @parsec@.

Covers everything larch manifests need: tables, arrays of tables, dotted
keys, all four string forms, integers (dec/hex/oct/bin), floats, booleans,
arrays, inline tables. Date-times are kept as raw text ('VDatetime').
Format-preserving editing (for @larch add@) is a separate, later concern.
-}
module Larch.Toml (
    Value (..),
    Table,
    parseToml,
    typeName,
    renderString,
) where

import Control.Monad (foldM, void)
import Data.Char
import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Numeric (readHex, readOct, showHex)
import Text.Parsec hiding (newline)
import Text.Parsec.String (Parser)

data Value
    = VString String
    | VInt Integer
    | VFloat Double
    | VBool Bool
    | VDatetime String
    | VArray [Value]
    | VTable Table
    deriving (Eq, Show)

type Table = M.Map String Value

typeName :: Value -> String
typeName = \case
    VString _ -> "string"
    VInt _ -> "integer"
    VFloat _ -> "float"
    VBool _ -> "boolean"
    VDatetime _ -> "datetime"
    VArray _ -> "array"
    VTable _ -> "table"

-- | Render a TOML basic string (used when larch writes TOML files).
renderString :: String -> String
renderString s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc '\r' = "\\r"
    esc c
        | ord c < 0x20 || ord c == 0x7f =
            let h = showHex (ord c) "" in "\\u" ++ replicate (4 - length h) '0' ++ h
        | otherwise = [c]

------------------------------------------------------------------------------
-- Statements

data Stmt
    = SKeyVal SourcePos [String] Value
    | STable SourcePos [String]
    | SArrayTable SourcePos [String]

parseToml :: FilePath -> String -> Either String Table
parseToml name src = case parse document name src of
    Left e -> Left (show e)
    Right stmts -> build stmts

document :: Parser [Stmt]
document = skipBlank *> many (stmt <* skipBlank) <* eof

ws :: Parser ()
ws = skipMany (oneOf " \t")

comment :: Parser ()
comment = char '#' *> skipMany (noneOf "\n")

newline :: Parser ()
newline = void (string "\n" <|> try (string "\r\n"))

-- | Whitespace, comments and newlines.
skipBlank :: Parser ()
skipBlank = skipMany (void (oneOf " \t") <|> comment <|> newline)

endOfStmt :: Parser ()
endOfStmt = ws *> optional comment *> (newline <|> eof) <?> "end of line"

stmt :: Parser Stmt
stmt = do
    pos <- getPosition
    s <-
        choice
            [ try (string "[[") *> ws *> (SArrayTable pos <$> key) <* ws <* string "]]"
            , char '[' *> ws *> (STable pos <$> key) <* ws <* char ']'
            , do
                k <- key
                ws *> char '=' *> ws
                SKeyVal pos k <$> value
            ]
    endOfStmt
    pure s

------------------------------------------------------------------------------
-- Keys

key :: Parser [String]
key = simpleKey `sepBy1` try (ws *> char '.' <* ws)

simpleKey :: Parser String
simpleKey = basicString <|> literalString <|> many1 (satisfy isBare) <?> "key"

isBare :: Char -> Bool
isBare c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '_' || c == '-'

------------------------------------------------------------------------------
-- Values

value :: Parser Value
value =
    choice
        [ VString <$> try mlBasicString
        , VString <$> basicString
        , VString <$> try mlLiteralString
        , VString <$> literalString
        , VBool True <$ try (string "true" <* notFollowedBy (satisfy isBare))
        , VBool False <$ try (string "false" <* notFollowedBy (satisfy isBare))
        , array
        , inlineTable
        , try datetime
        , number
        ]
        <?> "value"

basicString :: Parser String
basicString = between (char '"') (char '"') (concat <$> many (escape <|> plain))
  where
    plain = (: []) <$> noneOf "\"\\\n"

escape :: Parser String
escape =
    char '\\'
        *> choice
            [ "\"" <$ char '"'
            , "\\" <$ char '\\'
            , "\b" <$ char 'b'
            , "\f" <$ char 'f'
            , "\n" <$ char 'n'
            , "\r" <$ char 'r'
            , "\t" <$ char 't'
            , "\ESC" <$ char 'e'
            , char 'u' *> hexN 4
            , char 'U' *> hexN 8
            ]
            <?> "escape sequence"
  where
    hexN n = do
        ds <- count n hexDigit
        case readHex ds of
            [(v, "")] | v <= 0x10FFFF -> pure [chr v]
            _ -> fail "invalid unicode escape"

mlBasicString :: Parser String
mlBasicString = string "\"\"\"" *> optional newline *> go
  where
    go =
        choice
            [ try (string "\"\"\"\"\"") >> pure "\"\""
            , try (string "\"\"\"\"") >> pure "\""
            , try (string "\"\"\"") >> pure ""
            , try (char '\\' *> ws *> newline *> skipMany (void (oneOf " \t") <|> newline)) >> go
            , (++) <$> escape <*> go
            , (:) <$> anyChar <*> go
            ]

literalString :: Parser String
literalString = between (char '\'') (char '\'') (many (noneOf "'\n"))

mlLiteralString :: Parser String
mlLiteralString = string "'''" *> optional newline *> go
  where
    go =
        choice
            [ try (string "'''''") >> pure "''"
            , try (string "''''") >> pure "'"
            , try (string "'''") >> pure ""
            , (:) <$> anyChar <*> go
            ]

array :: Parser Value
array = VArray <$> (char '[' *> skipBlank *> elems <* char ']')
  where
    elems =
        ( do
            v <- value
            skipBlank
            rest <- option [] (char ',' *> skipBlank *> elems)
            pure (v : rest)
        )
            <|> pure []

inlineTable :: Parser Value
inlineTable = do
    _ <- char '{' <* skipBlank
    kvs <- kv `sepEndBy` (char ',' *> skipBlank)
    _ <- char '}'
    case foldM (\t (k, v) -> insertNew k v t) M.empty kvs of
        Left e -> fail e
        Right t -> pure (VTable t)
  where
    kv = do
        k <- key
        ws *> char '=' *> ws
        v <- value
        skipBlank
        pure (k, v)

datetime :: Parser Value
datetime = do
    _ <- lookAhead (try (count 4 digit *> char '-') <|> try (count 2 digit *> char ':'))
    VDatetime <$> many1 (satisfy (\c -> isDigit c || c `elem` "-:.TZtz+"))

number :: Parser Value
number = do
    sign <- option "" (string "+" <|> string "-")
    let neg = sign == "-"
        applySign n = if neg then negate n else n
    choice
        [ try (string "inf") >> pure (VFloat (if neg then -1 / 0 else 1 / 0))
        , try (string "nan") >> pure (VFloat (0 / 0))
        , try (string "0x") >> VInt . applySign . readWith readHex <$> digitsOf hexDigit
        , try (string "0o") >> VInt . applySign . readWith readOct <$> digitsOf octDigit
        , try (string "0b") >> VInt . applySign . readBin <$> digitsOf (oneOf "01")
        , decimal neg
        ]
        <?> "number"
  where
    digitsOf p = filter (/= '_') <$> many1 (p <|> char '_')
    readWith f s = case f s of
        [(n, "")] -> n
        _ -> 0
    readBin = foldl (\a c -> a * 2 + toInteger (digitToInt c)) 0
    decimal neg = do
        intPart <- digitsOf digit
        frac <- optionMaybe (try (char '.' *> digitsOf digit))
        ex <- optionMaybe (oneOf "eE" *> ((++) <$> option "" (string "-" <|> ("" <$ string "+")) <*> digitsOf digit))
        let s = if neg then "-" else ""
        case (frac, ex) of
            (Nothing, Nothing) -> pure (VInt (read (s ++ intPart)))
            _ ->
                pure . VFloat . read $
                    s ++ intPart ++ "." ++ maybe "0" id frac ++ maybe "" ('e' :) ex

------------------------------------------------------------------------------
-- Building the table tree

build :: [Stmt] -> Either String Table
build = go [] M.empty
  where
    go _ t [] = Right t
    go cur t (s : ss) = case s of
        STable pos path -> at pos (ensureTable path t) >>= \t' -> go path t' ss
        SArrayTable pos path -> at pos (appendTable path t) >>= \t' -> go path t' ss
        SKeyVal pos k v -> at pos (insertNew (cur ++ k) v t) >>= \t' -> go cur t' ss
    at pos = either (\e -> Left (show pos ++ ":\n" ++ e)) Right

{- | Walk to @path@, creating intermediate tables (and descending into the
last element of arrays of tables), then apply @f@ to the leaf.
-}
alterAt :: [String] -> (Maybe Value -> Either String Value) -> Table -> Either String Table
alterAt [] _ _ = Left "empty key"
alterAt [k] f t = do
    v <- f (M.lookup k t)
    pure (M.insert k v t)
alterAt (k : ks) f t = case M.lookup k t of
    Nothing -> descend M.empty
    Just (VTable sub) -> descend sub
    Just (VArray vs)
        | not (null vs)
        , VTable sub <- last vs -> do
            sub' <- alterAt ks f sub
            pure (M.insert k (VArray (init vs ++ [VTable sub'])) t)
    Just v -> Left ("key `" ++ k ++ "` is a " ++ typeName v ++ ", not a table")
  where
    descend sub = do
        sub' <- alterAt ks f sub
        pure (M.insert k (VTable sub') t)

insertNew :: [String] -> Value -> Table -> Either String Table
insertNew path v = alterAt path $ \case
    Nothing -> Right v
    Just _ -> Left ("duplicate key `" ++ intercalate "." path ++ "`")

ensureTable :: [String] -> Table -> Either String Table
ensureTable path = alterAt path $ \case
    Nothing -> Right (VTable M.empty)
    Just v@(VTable _) -> Right v
    Just v -> Left ("`" ++ intercalate "." path ++ "` is already defined as a " ++ typeName v)

appendTable :: [String] -> Table -> Either String Table
appendTable path = alterAt path $ \case
    Nothing -> Right (VArray [VTable M.empty])
    Just (VArray vs) -> Right (VArray (vs ++ [VTable M.empty]))
    Just v -> Left ("`" ++ intercalate "." path ++ "` is already defined as a " ++ typeName v)
