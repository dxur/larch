{- | Characters. Classification is ASCII (plus Latin-1 spaces); characters
outside ASCII are neither letters, digits nor punctuation here.
-}
module Data.Char (
    Char,
    String,
    ord,
    chr,
    isSpace,
    isDigit,
    isOctDigit,
    isHexDigit,
    isAlpha,
    isLetter,
    isAlphaNum,
    isUpper,
    isLower,
    isPunctuation,
    isSymbol,
    isControl,
    isPrint,
    isAscii,
    isSeparator,
    toUpper,
    toLower,
    digitToInt,
    intToDigit,
) where

ord :: Char -> Int
ord = ordChar

chr :: Int -> Char
chr = chrInt

isOctDigit, isHexDigit, isAlpha, isLetter, isAlphaNum, isUpper, isLower :: Char -> Bool
isOctDigit c = c >= '0' && c <= '7'
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
isUpper c = c >= 'A' && c <= 'Z'
isLower c = c >= 'a' && c <= 'z'
isAlpha c = isLower c || isUpper c
isLetter = isAlpha
isAlphaNum c = isAlpha c || isDigit c

isPunctuation, isSymbol, isControl, isPrint, isAscii, isSeparator :: Char -> Bool
isPunctuation c = c `elem` "!\"#%&'()*,-./:;?@[\\]_{}"
isSymbol c = c `elem` "$+<=>^`|~"
isControl c = c < ' ' || c == '\DEL'
isPrint c = c >= ' ' && c < '\DEL'
isAscii c = c <= '\DEL'
isSeparator c = c == ' ' || c == '\xa0'

toUpper, toLower :: Char -> Char
toUpper c = if isLower c then chrInt (ordChar c - 32) else c
toLower c = if isUpper c then chrInt (ordChar c + 32) else c

digitToInt :: Char -> Int
digitToInt c
    | isDigit c = ordChar c - 48
    | c >= 'a' && c <= 'f' = ordChar c - 87
    | c >= 'A' && c <= 'F' = ordChar c - 55
    | otherwise = panic ("Data.Char.digitToInt: not a digit " ++ show c)

intToDigit :: Int -> Char
intToDigit n
    | n >= 0 && n <= 9 = chrInt (48 + n)
    | n >= 10 && n <= 15 = chrInt (87 + n)
    | otherwise = panic ("Data.Char.intToDigit: not a digit " ++ show n)
