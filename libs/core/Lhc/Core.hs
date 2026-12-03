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
    Program (..),
    Prim (..),
    Result (..),
    Handle (..),
    Chan (..),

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
-}
data Program a where
    Done :: a -> Program a
    Do :: Prim r -> (r -> Program a) -> Program a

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
    ReadLine :: Handle -> Prim (Result [Char] [Char])
    ReadAll :: Handle -> Prim (Result [Char] [Char])
    GetArgs :: Prim [[Char]]
    -- Threads: share nothing, talk over channels. A value sent (or a
    -- program spawned) is the receiver's own from then on.
    Spawn :: Program () -> Prim ()
    NewChan :: Prim (Chan a)
    Send :: Chan a -> a -> Prim ()
    Recv :: Chan a -> Prim a

-- | The outcome of something that can fail in an expected way.
data Result e a = Ok a | Err e

-- | An open file or standard stream (0, 1, 2: stdin, stdout, stderr).
data Handle = Handle Int

-- | A channel between threads.
data Chan a = Chan Int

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

showInt :: Int -> [Char]
showInt = builtin
{-# NOINLINE showInt #-}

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
