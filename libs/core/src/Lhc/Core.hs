{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE GADTs #-}

{- | Lang items: the types and functions the compiler gives meaning to.

Builtins are declared with their type and a placeholder body; lhc ignores the
body and supplies the implementation. 'Prim' constructors are the runtime's
primitive table: the only way a program touches the outside world.
-}
module Lhc.Core (
    -- * Wired-in types
    Char,
    Bool (..),
    Integer,
    Int,

    -- * Programs
    IO (..),
    Prim (..),
    Result (..),
    Handle (..),

    -- * Builtins
    integerToInt,
    addInt,
    subInt,
    mulInt,
    quotInt,
    remInt,
    negateInt,
    eqInt,
    ltInt,
    leInt,
    showInt,
    eqChar,
    ltChar,
    ordChar,
    chrInt,
    panic,
) where

import GHC.Num.Integer (Integer)
import GHC.Types (Bool (..), Char)

-- | Machine integer (64-bit). Opaque: values are supplied by the runtime.
data Int

{- | A program: a pure description of a state machine. @Do p k@ asks the
runtime to perform @p@ and continue with @k@ applied to its result.

Named @IO@ so programs read like Haskell, but it is not GHC's @IO@: it is
an ordinary data type, and running it is the runtime's job.
-}
data IO a where
    Done :: a -> IO a
    Do :: Prim r -> (r -> IO a) -> IO a

{- | The closed primitive table: everything a program can ask of the world.
Expected failures (a missing file, the end of input) come back as 'Err'.
-}
data Prim r where
    -- Files and the standard streams.
    OpenRead :: [Char] -> Prim (Result [Char] Handle)
    OpenWrite :: [Char] -> Prim (Result [Char] Handle)
    OpenAppend :: [Char] -> Prim (Result [Char] Handle)
    Close :: Handle -> Prim (Result [Char] ())
    Write :: Handle -> [Char] -> Prim (Result [Char] ())
    -- One character. A failure is kept on the handle and reported by the
    -- next 'Write' (which may be empty), so output can stream a character
    -- at a time without a 'Result' per character.
    PutChar :: Handle -> Char -> Prim ()
    ReadLine :: Handle -> Prim (Result [Char] [Char])
    ReadAll :: Handle -> Prim (Result [Char] [Char])
    GetArgs :: Prim [[Char]]

-- | The outcome of something that can fail in an expected way.
data Result e a = Ok a | Err e

-- | An open file or standard stream (0, 1, 2: stdin, stdout, stderr).
data Handle = Handle Int

builtin :: a
builtin = builtin
{-# NOINLINE builtin #-}

integerToInt :: Integer -> Int
integerToInt = builtin
{-# NOINLINE integerToInt #-}

addInt, subInt, mulInt, quotInt, remInt :: Int -> Int -> Int
addInt = builtin
subInt = builtin
mulInt = builtin
quotInt = builtin
remInt = builtin
{-# NOINLINE addInt #-}
{-# NOINLINE subInt #-}
{-# NOINLINE mulInt #-}
{-# NOINLINE quotInt #-}
{-# NOINLINE remInt #-}

negateInt :: Int -> Int
negateInt = builtin
{-# NOINLINE negateInt #-}

eqInt, ltInt, leInt :: Int -> Int -> Bool
eqInt = builtin
ltInt = builtin
leInt = builtin
{-# NOINLINE eqInt #-}
{-# NOINLINE ltInt #-}
{-# NOINLINE leInt #-}

{- | Decimal digits. The runtime implements it; this definition is its
specification, which the compiler unfolds where the result is consumed as
it is produced (so no list is built). Calls left over are the builtin.
-}
showInt :: Int -> [Char]
showInt n = case ltInt n 0 of
    False -> showDigits (topPower n 1) n
    True -> case eqInt n (subInt (negateInt 9223372036854775807) 1) of
        True -> '-' : '9' : showDigits 100000000000000000 223372036854775808
        False -> '-' : showInt (negateInt n)
{-# NOINLINE showInt #-}

-- | The largest power of ten not above @n@ (from @p@; 1 when @n < 10@).
topPower :: Int -> Int -> Int
topPower n p = case leInt p (quotInt n 10) of
    True -> topPower n (mulInt p 10)
    False -> p

-- | The digits of @m@, from the place value @p@ down.
showDigits :: Int -> Int -> [Char]
showDigits p m = case eqInt p 0 of
    True -> []
    False -> chrInt (addInt 48 (quotInt m p)) : showDigits (quotInt p 10) (remInt m p)

-- | Numeric literals in this module (RebindableSyntax).
fromInteger :: Integer -> Int
fromInteger = integerToInt

eqChar, ltChar :: Char -> Char -> Bool
eqChar = builtin
ltChar = builtin
{-# NOINLINE eqChar #-}
{-# NOINLINE ltChar #-}

ordChar :: Char -> Int
ordChar = builtin
{-# NOINLINE ordChar #-}

chrInt :: Int -> Char
chrInt = builtin
{-# NOINLINE chrInt #-}

-- | Stop the program: a bug, not an expected failure. Caught by the runtime.
panic :: [Char] -> a
panic = builtin
{-# NOINLINE panic #-}
