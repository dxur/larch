{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NamedDefaults #-}
{-# OPTIONS_GHC -Wno-duplicate-exports #-}

{- | The M0 Prelude: just enough to write small programs. Everything here is
ordinary Haskell over "Lhc.Core".
-}
module Prelude (
    module Lhc.Core,
    module Prelude,
    default Num,
    default Eq,
    default Ord,
    default Show,
) where

import Lhc.Core

{- | Ambiguous types default to 'Int', like Haskell's standard defaulting
(which GHC applies only to base's classes). With NamedDefaults every class
constraining the ambiguous variable needs its own declaration.
-}
default Num (Int)
default Eq (Int)
default Ord (Int)
default Show (Int)

type String = [Char]

-- Syntax hooks (RebindableSyntax) ------------------------------------------

ifThenElse :: Bool -> a -> a -> a
ifThenElse True t _ = t
ifThenElse False _ e = e

-- Classes ------------------------------------------------------------------

class Eq a where
    (==) :: a -> a -> Bool

(/=) :: Eq a => a -> a -> Bool
a /= b = not (a == b)

class Eq a => Ord a where
    (<) :: a -> a -> Bool
    (<=) :: a -> a -> Bool

(>), (>=) :: Ord a => a -> a -> Bool
a > b = b < a
a >= b = b <= a

class Num a where
    (+) :: a -> a -> a
    (-) :: a -> a -> a
    (*) :: a -> a -> a
    negate :: a -> a
    fromInteger :: Integer -> a

class Show a where
    show :: a -> String

class Monad m where
    return :: a -> m a
    (>>=) :: m a -> (a -> m b) -> m b

(>>) :: Monad m => m a -> m b -> m b
m >> n = m >>= \_ -> n

infixl 1 >>=, >>
infix 4 ==, /=, <, <=, >, >=
infixl 6 +, -
infixl 7 *, `quot`, `rem`
infixr 5 ++
infixr 3 &&
infixr 2 ||
infixr 0 $
infixr 9 .

-- Instances ----------------------------------------------------------------

instance Eq Int where (==) = eqInt
instance Ord Int where
    (<) = ltInt
    (<=) = leInt
instance Num Int where
    (+) = addInt
    (-) = subInt
    (*) = mulInt
    negate = negateInt
    fromInteger = integerToInt
instance Show Int where show = showInt

instance Eq Char where (==) = eqChar
instance Ord Char where
    (<) = ltChar
    a <= b = not (b < a)

instance Eq Bool where
    True == True = True
    False == False = True
    _ == _ = False

instance Eq a => Eq [a] where
    [] == [] = True
    (x : xs) == (y : ys) = x == y && xs == ys
    _ == _ = False

instance Show Bool where
    show True = "True"
    show False = "False"

instance Show Char where
    show c = ['\'', c, '\'']

-- | @do@-notation over 'Result': the first 'Err' stops the rest.
instance Monad (Result e) where
    return = Ok
    Ok a >>= f = f a
    Err e >>= _ = Err e

instance Monad Program where
    return = Done
    Done a >>= f = f a
    Do p k >>= f = Do p (\r -> k r >>= f)

-- Functions ----------------------------------------------------------------

quot, rem :: Int -> Int -> Int
quot = quotInt
rem = remInt

-- | The last guard: @| otherwise = ...@.
otherwise :: Bool
otherwise = True

not :: Bool -> Bool
not True = False
not False = True

(&&), (||) :: Bool -> Bool -> Bool
True && b = b
False && _ = False
True || _ = True
False || b = b

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

($) :: (a -> b) -> a -> b
f $ x = f x

(.) :: (b -> c) -> (a -> b) -> a -> c
(f . g) x = f (g x)

(++) :: [a] -> [a] -> [a]
[] ++ ys = ys
(x : xs) ++ ys = x : (xs ++ ys)

map :: (a -> b) -> [a] -> [b]
map _ [] = []
map f (x : xs) = f x : map f xs

foldr :: (a -> b -> b) -> b -> [a] -> b
foldr _ z [] = z
foldr f z (x : xs) = f x (foldr f z xs)

length :: [a] -> Int
length = go 0
  where
    go n [] = n
    go n (_ : xs) = go (n + 1) xs

take :: Int -> [a] -> [a]
take n xs = if n <= 0 then [] else case xs of
    [] -> []
    y : ys -> y : take (n - 1) ys

-- | Parse a decimal integer (with optional leading '-'); panics on bad input.
readInt :: String -> Int
readInt ('-' : ds) = negate (readInt ds)
readInt ds = go 0 ds
  where
    go acc [] = acc
    go acc (c : cs) =
        let d = ordChar c - 48
         in if d < 0 || d > 9 then panic ("readInt: not a number: " ++ ds) else go (acc * 10 + d) cs

-- | Fails with a panic; M1 replaces partial functions with total ones.
error :: String -> a
error = panic

-- Programs -----------------------------------------------------------------

-- Handles: the standard streams and files. Everything below is plain
-- Haskell over the primitives in "Lhc.Core".

stdin, stdout, stderr :: Handle
stdin = Handle 0
stdout = Handle 1
stderr = Handle 2

hPutStr :: Handle -> String -> Program (Result String ())
hPutStr h s = Do (Write h s) Done

hGetLine :: Handle -> Program (Result String String)
hGetLine h = Do (ReadLine h) Done

-- | The rest of the handle's contents.
hGetContents :: Handle -> Program (Result String String)
hGetContents h = Do (ReadAll h) Done

hClose :: Handle -> Program (Result String ())
hClose h = Do (Close h) Done

openFile, createFile, openAppend :: String -> Program (Result String Handle)
openFile p = Do (OpenRead p) Done
createFile p = Do (OpenWrite p) Done
openAppend p = Do (OpenAppend p) Done

-- | Output to the standard streams cannot usefully fail; errors are ignored.
putStr, putStrLn, eputStr, eputStrLn :: String -> Program ()
putStr s = Do (Write stdout s) (\_ -> Done ())
putStrLn s = putStr (s ++ "\n")
eputStr s = Do (Write stderr s) (\_ -> Done ())
eputStrLn s = eputStr (s ++ "\n")

print :: Show a => a -> Program ()
print x = putStrLn (show x)

-- | A line of standard input ("" at the end of input).
getLine :: Program String
getLine = Do (ReadLine stdin) (\r -> Done (fromResult "" r))

getArgs :: Program [String]
getArgs = Do GetArgs Done

readFile :: String -> Program (Result String String)
readFile p = do
    r <- openFile p
    case r of
        Err e -> return (Err e)
        Ok h -> do
            s <- hGetContents h
            _ <- hClose h
            return s

writeFile, appendFile :: String -> String -> Program (Result String ())
writeFile p s = createFile p >>= writeAll s
appendFile p s = openAppend p >>= writeAll s

writeAll :: String -> Result String Handle -> Program (Result String ())
writeAll _ (Err e) = return (Err e)
writeAll s (Ok h) = do
    w <- hPutStr h s
    c <- hClose h
    return (w >>= \_ -> c)

fromResult :: a -> Result e a -> a
fromResult _ (Ok a) = a
fromResult d (Err _) = d

-- Threads ------------------------------------------------------------------

-- | Run a program on a new thread. It shares nothing with this one.
spawn :: Program () -> Program ()
spawn p = Do (Spawn p) Done

newChan :: Program (Chan a)
newChan = Do NewChan Done

-- | Hand a value to whoever receives on the channel (never blocks).
send :: Chan a -> a -> Program ()
send c x = Do (Send c x) Done

-- | Wait for the next value on the channel.
recv :: Chan a -> Program a
recv c = Do (Recv c) Done

mapM_ :: Monad m => (a -> m ()) -> [a] -> m ()
mapM_ _ [] = return ()
mapM_ f (x : xs) = f x >> mapM_ f xs
