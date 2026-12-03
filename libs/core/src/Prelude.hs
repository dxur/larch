{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NamedDefaults #-}
{-# OPTIONS_GHC -Wno-duplicate-exports #-}

{- | The Prelude: Haskell 2010's, over "Lhc.Core", plus the Functor /
Applicative / Monad / Semigroup / Monoid hierarchy. Everything here is
ordinary Haskell; the compiler turns the list functions into loops (fusing
producers into consumers, and accumulated lists into buffers).

Differences from base:

* 'Int' is the only number type ('Integer' exists only for literals), so
  the numeric functions ('div', 'gcd', '^', ...) are on 'Int' and there are
  no 'Integral' / 'Fractional' / 'Floating' classes.
* List functions are on lists ('Foldable' / 'Traversable' are not here).
* @[a .. b]@ syntax is GHC's own and cannot be rebound: write
  @enumFromTo a b@.
* @deriving@ is not available; write the instances.
-}
module Prelude (
    module Lhc.Core,
    module Prelude,
    seq,
    default Num,
    default Eq,
    default Ord,
    default Show,
    default Enum,
    default Read,
    default Bounded,
) where

import GHC.Prim (seq)
import Lhc.Core

{- | Ambiguous types default to 'Int', like Haskell's standard defaulting
(which GHC applies only to base's classes). With NamedDefaults every class
constraining the ambiguous variable needs its own declaration.
-}
default Num (Int)
default Eq (Int)
default Ord (Int)
default Show (Int)
default Enum (Int)
default Read (Int)
default Bounded (Int)

type String = [Char]
type ShowS = String -> String

data Ordering = LT | EQ | GT
data Maybe a = Nothing | Just a
data Either a b = Left a | Right b

infixr 9 .
infixr 8 ^
infixl 7 *, `quot`, `rem`, `div`, `mod`
infixl 6 +, -
infixr 6 <>
infixr 5 ++
infix 4 ==, /=, <, <=, >, >=, `elem`, `notElem`
infixl 4 <$>, <$, $>, <*>, *>, <*
infixr 3 &&
infixr 2 ||
infixl 1 >>=, >>
infixr 1 =<<
infixr 0 $, $!
infixl 9 !!

-- Syntax hooks (RebindableSyntax) ------------------------------------------

ifThenElse :: Bool -> a -> a -> a
ifThenElse True t _ = t
ifThenElse False _ e = e

-- Classes ------------------------------------------------------------------

class Eq a where
    (==), (/=) :: a -> a -> Bool
    x == y = not (x /= y)
    x /= y = not (x == y)

class Eq a => Ord a where
    compare :: a -> a -> Ordering
    (<), (<=), (>), (>=) :: a -> a -> Bool
    max, min :: a -> a -> a
    compare x y = if x == y then EQ else if x <= y then LT else GT
    x < y = case compare x y of
        LT -> True
        _ -> False
    x <= y = case compare x y of
        GT -> False
        _ -> True
    x > y = y < x
    x >= y = y <= x
    max x y = if x <= y then y else x
    min x y = if x <= y then x else y

class Num a where
    (+), (-), (*) :: a -> a -> a
    negate, abs, signum :: a -> a
    fromInteger :: Integer -> a
    x - y = x + negate y
    negate x = 0 - x

class Enum a where
    succ, pred :: a -> a
    toEnum :: Int -> a
    fromEnum :: a -> Int
    enumFrom :: a -> [a]
    enumFromThen :: a -> a -> [a]
    enumFromTo :: a -> a -> [a]
    enumFromThenTo :: a -> a -> a -> [a]
    succ x = toEnum (fromEnum x + 1)
    pred x = toEnum (fromEnum x - 1)
    enumFrom x = map toEnum (enumFrom (fromEnum x))
    enumFromThen x y = map toEnum (enumFromThen (fromEnum x) (fromEnum y))
    enumFromTo x y = map toEnum (enumFromTo (fromEnum x) (fromEnum y))
    enumFromThenTo x y z = map toEnum (enumFromThenTo (fromEnum x) (fromEnum y) (fromEnum z))

class Bounded a where
    minBound, maxBound :: a

class Show a where
    showsPrec :: Int -> a -> ShowS
    show :: a -> String
    showList :: [a] -> ShowS
    showsPrec _ x s = show x ++ s
    show x = showsPrec 0 x ""
    showList xs s = showListWith shows xs s

{- | Parsing: 'readsPrec' gives every parse of a prefix with the rest of the
input. Instances: 'Int', 'Bool', 'Char', lists, 'Maybe', pairs.
-}
class Read a where
    readsPrec :: Int -> String -> [(a, String)]
    readList :: String -> [([a], String)]
    readList s = readListWith (readsPrec 0) s

class Semigroup a where
    (<>) :: a -> a -> a

class Semigroup a => Monoid a where
    mempty :: a
    mappend :: a -> a -> a
    mconcat :: [a] -> a
    mappend = (<>)
    mconcat = foldr mappend mempty

class Functor f where
    fmap :: (a -> b) -> f a -> f b
    (<$) :: a -> f b -> f a
    x <$ m = fmap (\_ -> x) m

class Functor f => Applicative f where
    pure :: a -> f a
    (<*>) :: f (a -> b) -> f a -> f b
    (*>) :: f a -> f b -> f b
    (<*) :: f a -> f b -> f a
    liftA2 :: (a -> b -> c) -> f a -> f b -> f c
    a *> b = liftA2 (\_ y -> y) a b
    a <* b = liftA2 (\x _ -> x) a b
    liftA2 f a b = fmap f a <*> b

class Applicative m => Monad m where
    (>>=) :: m a -> (a -> m b) -> m b
    (>>) :: m a -> m b -> m b
    return :: a -> m a
    m >> k = m >>= \_ -> k
    return = pure

-- | A failed pattern match in @do@ (@Just x <- ...@).
class Monad m => MonadFail m where
    fail :: String -> m a

-- Instances: basic types ---------------------------------------------------

instance Eq Int where
    (==) = eqInt
    a /= b = not (eqInt a b)
instance Ord Int where
    compare a b = if ltInt a b then LT else if eqInt a b then EQ else GT
    (<) = ltInt
    (<=) = leInt
    a > b = ltInt b a
    a >= b = leInt b a
    max a b = if leInt a b then b else a
    min a b = if leInt a b then a else b
instance Num Int where
    (+) = addInt
    (-) = subInt
    (*) = mulInt
    negate = negateInt
    abs n = if ltInt n 0 then negateInt n else n
    signum n = if ltInt n 0 then -1 else if eqInt n 0 then 0 else 1
    fromInteger = integerToInt
instance Enum Int where
    succ n = n + 1
    pred n = n - 1
    toEnum n = n
    fromEnum n = n
    enumFrom n = n : enumFrom (n + 1)
    enumFromThen a b = go a
      where
        go n = n : go (n + d)
        d = b - a
    enumFromTo a b = if a > b then [] else a : enumFromTo (a + 1) b
    enumFromThenTo a b c = if b >= a then up a else down a
      where
        d = b - a
        up n = if n > c then [] else n : up (n + d)
        down n = if n < c then [] else n : down (n + d)
instance Bounded Int where
    minBound = negateInt 9223372036854775807 - 1
    maxBound = 9223372036854775807
instance Show Int where
    show = showInt
    showsPrec p n s = if p > 6 && n < 0 then '(' : showInt n ++ (')' : s) else showInt n ++ s

instance Eq Char where
    (==) = eqChar
    a /= b = not (eqChar a b)
instance Ord Char where
    compare a b = if ltChar a b then LT else if eqChar a b then EQ else GT
    (<) = ltChar
    a <= b = not (ltChar b a)
    a > b = ltChar b a
    a >= b = not (ltChar a b)
instance Enum Char where
    succ c = chrInt (ordChar c + 1)
    pred c = chrInt (ordChar c - 1)
    toEnum = chrInt
    fromEnum = ordChar
    enumFrom c = enumFromTo c '\1114111'
    enumFromTo a b = go (ordChar a)
      where
        z = ordChar b
        go n = if n > z then [] else chrInt n : go (n + 1)
instance Bounded Char where
    minBound = '\0'
    maxBound = '\1114111'
instance Show Char where
    showsPrec _ '\'' s = '\'' : '\\' : '\'' : '\'' : s
    showsPrec _ c s = '\'' : showLitChar c ('\'' : s)
    showList cs s = '"' : showLitString cs ('"' : s)

instance Eq Bool where
    True == True = True
    False == False = True
    _ == _ = False
instance Ord Bool where
    compare a b = compare (fromEnum a) (fromEnum b)
instance Enum Bool where
    toEnum n = if n == 0 then False else True
    fromEnum False = 0
    fromEnum True = 1
instance Bounded Bool where
    minBound = False
    maxBound = True
instance Show Bool where
    show True = "True"
    show False = "False"

instance Eq () where _ == _ = True
instance Ord () where compare _ _ = EQ
instance Show () where show _ = "()"
instance Semigroup () where _ <> _ = ()
instance Monoid () where mempty = ()

instance Eq Ordering where
    a == b = eqInt (fromEnum a) (fromEnum b)
instance Ord Ordering where
    compare a b = compare (fromEnum a) (fromEnum b)
instance Enum Ordering where
    toEnum 0 = LT
    toEnum 1 = EQ
    toEnum _ = GT
    fromEnum LT = 0
    fromEnum EQ = 1
    fromEnum GT = 2
instance Bounded Ordering where
    minBound = LT
    maxBound = GT
instance Show Ordering where
    show LT = "LT"
    show EQ = "EQ"
    show GT = "GT"
instance Semigroup Ordering where
    LT <> _ = LT
    EQ <> y = y
    GT <> _ = GT
instance Monoid Ordering where mempty = EQ

-- Instances: lists ---------------------------------------------------------

instance Eq a => Eq [a] where
    [] == [] = True
    (x : xs) == (y : ys) = x == y && xs == ys
    _ == _ = False
instance Ord a => Ord [a] where
    compare [] [] = EQ
    compare [] (_ : _) = LT
    compare (_ : _) [] = GT
    compare (x : xs) (y : ys) = case compare x y of
        EQ -> compare xs ys
        o -> o
instance Show a => Show [a] where
    showsPrec _ = showList
instance Semigroup [a] where (<>) = (++)
instance Monoid [a] where mempty = []
instance Functor [] where fmap = map
instance Applicative [] where
    pure x = [x]
    fs <*> xs = concatMap (\f -> map f xs) fs
    liftA2 f xs ys = concatMap (\x -> map (f x) ys) xs
    xs *> ys = concatMap (\_ -> ys) xs
instance Monad [] where
    xs >>= f = concatMap f xs
instance MonadFail [] where fail _ = []

-- Instances: Maybe ---------------------------------------------------------

instance Eq a => Eq (Maybe a) where
    Nothing == Nothing = True
    Just a == Just b = a == b
    _ == _ = False
instance Ord a => Ord (Maybe a) where
    compare Nothing Nothing = EQ
    compare Nothing (Just _) = LT
    compare (Just _) Nothing = GT
    compare (Just a) (Just b) = compare a b
instance Show a => Show (Maybe a) where
    showsPrec _ Nothing s = "Nothing" ++ s
    showsPrec d (Just a) s = showParen (d > 10) (showString "Just " . showsPrec 11 a) s
instance Semigroup a => Semigroup (Maybe a) where
    Nothing <> b = b
    a <> Nothing = a
    Just a <> Just b = Just (a <> b)
instance Semigroup a => Monoid (Maybe a) where mempty = Nothing
instance Functor Maybe where
    fmap _ Nothing = Nothing
    fmap f (Just a) = Just (f a)
instance Applicative Maybe where
    pure = Just
    Just f <*> m = fmap f m
    Nothing <*> _ = Nothing
    liftA2 f (Just a) (Just b) = Just (f a b)
    liftA2 _ _ _ = Nothing
    Just _ *> m = m
    Nothing *> _ = Nothing
instance Monad Maybe where
    Just a >>= f = f a
    Nothing >>= _ = Nothing
instance MonadFail Maybe where fail _ = Nothing

-- Instances: Either --------------------------------------------------------

instance (Eq a, Eq b) => Eq (Either a b) where
    Left a == Left b = a == b
    Right a == Right b = a == b
    _ == _ = False
instance (Ord a, Ord b) => Ord (Either a b) where
    compare (Left a) (Left b) = compare a b
    compare (Left _) (Right _) = LT
    compare (Right _) (Left _) = GT
    compare (Right a) (Right b) = compare a b
instance (Show a, Show b) => Show (Either a b) where
    showsPrec d (Left a) s = showParen (d > 10) (showString "Left " . showsPrec 11 a) s
    showsPrec d (Right b) s = showParen (d > 10) (showString "Right " . showsPrec 11 b) s
instance Functor (Either e) where
    fmap _ (Left e) = Left e
    fmap f (Right a) = Right (f a)
instance Applicative (Either e) where
    pure = Right
    Left e <*> _ = Left e
    Right f <*> m = fmap f m
    Left e *> _ = Left e
    Right _ *> m = m
instance Monad (Either e) where
    Left e >>= _ = Left e
    Right a >>= f = f a

-- Instances: tuples --------------------------------------------------------

instance (Eq a, Eq b) => Eq (a, b) where
    (a, b) == (c, d) = a == c && b == d
instance (Ord a, Ord b) => Ord (a, b) where
    compare (a, b) (c, d) = case compare a c of
        EQ -> compare b d
        o -> o
instance (Show a, Show b) => Show (a, b) where
    showsPrec _ (a, b) s = '(' : shows a (',' : shows b (')' : s))
instance (Semigroup a, Semigroup b) => Semigroup (a, b) where
    (a, b) <> (c, d) = (a <> c, b <> d)
instance (Monoid a, Monoid b) => Monoid (a, b) where mempty = (mempty, mempty)
instance Functor ((,) a) where fmap f (a, b) = (a, f b)

instance (Eq a, Eq b, Eq c) => Eq (a, b, c) where
    (a, b, c) == (d, e, f) = a == d && b == e && c == f
instance (Ord a, Ord b, Ord c) => Ord (a, b, c) where
    compare (a, b, c) (d, e, f) = compare a d <> compare b e <> compare c f
instance (Show a, Show b, Show c) => Show (a, b, c) where
    showsPrec _ (a, b, c) s = '(' : shows a (',' : shows b (',' : shows c (')' : s)))

instance (Show a, Show b, Show c, Show d) => Show (a, b, c, d) where
    showsPrec _ (a, b, c, d) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (')' : s))))
instance (Eq a, Eq b, Eq c, Eq d) => Eq (a, b, c, d) where
    (a, b, c, d) == (a', b', c', d') = a == a' && b == b' && c == c' && d == d'
instance (Ord a, Ord b, Ord c, Ord d) => Ord (a, b, c, d) where
    compare (a, b, c, d) (a', b', c', d') = compare a a' <> compare b b' <> compare c c' <> compare d d'
instance (Show a, Show b, Show c, Show d, Show e) => Show (a, b, c, d, e) where
    showsPrec _ (a, b, c, d, e) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (')' : s)))))
instance (Eq a, Eq b, Eq c, Eq d, Eq e) => Eq (a, b, c, d, e) where
    (a, b, c, d, e) == (a', b', c', d', e') = a == a' && b == b' && c == c' && d == d' && e == e'
instance (Ord a, Ord b, Ord c, Ord d, Ord e) => Ord (a, b, c, d, e) where
    compare (a, b, c, d, e) (a', b', c', d', e') = compare a a' <> compare b b' <> compare c c' <> compare d d' <> compare e e'
instance (Show a, Show b, Show c, Show d, Show e, Show f) => Show (a, b, c, d, e, f) where
    showsPrec _ (a, b, c, d, e, f) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (')' : s))))))
instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f) => Eq (a, b, c, d, e, f) where
    (a, b, c, d, e, f) == (a', b', c', d', e', f') = a == a' && b == b' && c == c' && d == d' && e == e' && f == f'
instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => Ord (a, b, c, d, e, f) where
    compare (a, b, c, d, e, f) (a', b', c', d', e', f') = compare a a' <> compare b b' <> compare c c' <> compare d d' <> compare e e' <> compare f f'
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g) => Show (a, b, c, d, e, f, g) where
    showsPrec _ (a, b, c, d, e, f, g) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (')' : s)))))))
instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g) => Eq (a, b, c, d, e, f, g) where
    (a, b, c, d, e, f, g) == (a', b', c', d', e', f', g') = a == a' && b == b' && c == c' && d == d' && e == e' && f == f' && g == g'
instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => Ord (a, b, c, d, e, f, g) where
    compare (a, b, c, d, e, f, g) (a', b', c', d', e', f', g') = compare a a' <> compare b b' <> compare c c' <> compare d d' <> compare e e' <> compare f f' <> compare g g'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h) => Show (a, b, c, d, e, f, g, h) where
    showsPrec _ (a, b, c, d, e, f, g, h) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (')' : s))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i) => Show (a, b, c, d, e, f, g, h, i) where
    showsPrec _ (a, b, c, d, e, f, g, h, i) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (')' : s)))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j) => Show (a, b, c, d, e, f, g, h, i, j) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (')' : s))))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k) => Show (a, b, c, d, e, f, g, h, i, j, k) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j, k) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (',' : shows k (')' : s)))))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l) => Show (a, b, c, d, e, f, g, h, i, j, k, l) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (',' : shows k (',' : shows l (')' : s))))))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (',' : shows k (',' : shows l (',' : shows m (')' : s)))))))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m, n) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (',' : shows k (',' : shows l (',' : shows m (',' : shows n (')' : s))))))))))))))
instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n, Show o) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
    showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) s = '(' : shows a (',' : shows b (',' : shows c (',' : shows d (',' : shows e (',' : shows f (',' : shows g (',' : shows h (',' : shows i (',' : shows j (',' : shows k (',' : shows l (',' : shows m (',' : shows n (',' : shows o (')' : s)))))))))))))))

-- Instances: programs ------------------------------------------------------

instance Functor IO where
    fmap f m = m >>= \a -> Done (f a)
instance Applicative IO where
    pure = Done
    mf <*> ma = mf >>= \f -> ma >>= \a -> Done (f a)
    liftA2 f ma mb = ma >>= \a -> mb >>= \b -> Done (f a b)
    ma *> mb = ma >>= \_ -> mb
instance Monad IO where
    Done a >>= f = f a
    Do p k >>= f = Do p (\r -> k r >>= f)
-- | A failed pattern match in an 'IO' @do@ block is a bug: it panics.
instance MonadFail IO where fail = panic

-- | @do@-notation over 'Result': the first 'Err' stops the rest.
instance Functor (Result e) where
    fmap _ (Err e) = Err e
    fmap f (Ok a) = Ok (f a)
instance Applicative (Result e) where
    pure = Ok
    Err e <*> _ = Err e
    Ok f <*> m = fmap f m
instance Monad (Result e) where
    Ok a >>= f = f a
    Err e >>= _ = Err e

-- Functions ----------------------------------------------------------------

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

($), ($!) :: (a -> b) -> a -> b
f $ x = f x
f $! x = x `seq` f x

(.) :: (b -> c) -> (a -> b) -> a -> c
(f . g) x = f (g x)

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f x = if p x then x else until p f (f x)

asTypeOf :: a -> a -> a
asTypeOf x _ = x

-- | Fails with a panic: a bug, not an expected failure.
error :: String -> a
error = panic

errorWithoutStackTrace :: String -> a
errorWithoutStackTrace = panic

undefined :: a
undefined = panic "Prelude.undefined"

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

bool :: a -> a -> Bool -> a
bool f _ False = f
bool _ t True = t

fst :: (a, b) -> a
fst (a, _) = a

snd :: (a, b) -> b
snd (_, b) = b

curry :: ((a, b) -> c) -> a -> b -> c
curry f a b = f (a, b)

uncurry :: (a -> b -> c) -> (a, b) -> c
uncurry f (a, b) = f a b

maybe :: b -> (a -> b) -> Maybe a -> b
maybe d _ Nothing = d
maybe _ f (Just a) = f a

either :: (a -> c) -> (b -> c) -> Either a b -> c
either f _ (Left a) = f a
either _ g (Right b) = g b

comparing :: Ord b => (a -> b) -> a -> a -> Ordering
comparing f a b = compare (f a) (f b)

-- Numbers ------------------------------------------------------------------

quot, rem, div, mod :: Int -> Int -> Int
quot = quotInt
rem = remInt
-- | Rounds toward negative infinity (as 'mod' takes the divisor's sign).
div a b = let q = quotInt a b in if (remInt a b /= 0) && ((remInt a b < 0) /= (b < 0)) then q - 1 else q
mod a b = let r = remInt a b in if (r /= 0) && ((r < 0) /= (b < 0)) then r + b else r

quotRem, divMod :: Int -> Int -> (Int, Int)
quotRem a b = (quot a b, rem a b)
divMod a b = (div a b, mod a b)

even, odd :: Int -> Bool
even n = remInt n 2 == 0
odd n = remInt n 2 /= 0

gcd, lcm :: Int -> Int -> Int
gcd a b = go (abs a) (abs b)
  where
    go x 0 = x
    go x y = go y (remInt x y)
lcm _ 0 = 0
lcm 0 _ = 0
lcm a b = abs (quot a (gcd a b) * b)

-- | Non-negative powers, by repeated squaring.
(^) :: Num a => a -> Int -> a
x0 ^ n0
    | n0 < 0 = panic "Prelude.^: negative exponent"
    | n0 == 0 = 1
    | otherwise = go x0 n0
  where
    go x n
        | even n = go (x * x) (quot n 2)
        | n == 1 = x
        | otherwise = acc (x * x) (quot n 2) x
    acc x n z
        | even n = acc (x * x) (quot n 2) z
        | n == 1 = x * z
        | otherwise = acc (x * x) (quot n 2) (x * z)

subtract :: Num a => a -> a -> a
subtract x y = y - x

-- | 'Int' is the only integral type.
fromIntegral :: Int -> Int
fromIntegral n = n

-- Lists --------------------------------------------------------------------

(++) :: [a] -> [a] -> [a]
[] ++ ys = ys
(x : xs) ++ ys = x : (xs ++ ys)

map :: (a -> b) -> [a] -> [b]
map _ [] = []
map f (x : xs) = f x : map f xs

filter :: (a -> Bool) -> [a] -> [a]
filter _ [] = []
filter p (x : xs) = if p x then x : filter p xs else filter p xs

head :: [a] -> a
head (x : _) = x
head [] = panic "Prelude.head: empty list"

last :: [a] -> a
last [x] = x
last (_ : xs) = last xs
last [] = panic "Prelude.last: empty list"

tail :: [a] -> [a]
tail (_ : xs) = xs
tail [] = panic "Prelude.tail: empty list"

init :: [a] -> [a]
init [_] = []
init (x : xs) = x : init xs
init [] = panic "Prelude.init: empty list"

null :: [a] -> Bool
null [] = True
null _ = False

length :: [a] -> Int
length = go 0
  where
    go n [] = n
    go n (_ : xs) = go (n + 1) xs

(!!) :: [a] -> Int -> a
xs !! n = if n < 0 then panic "Prelude.!!: negative index" else go xs n
  where
    go [] _ = panic "Prelude.!!: index too large"
    go (y : ys) k = if k == 0 then y else go ys (k - 1)

reverse :: [a] -> [a]
reverse l = go l []
  where
    go [] acc = acc
    go (x : xs) acc = go xs (x : acc)

foldr :: (a -> b -> b) -> b -> [a] -> b
foldr _ z [] = z
foldr f z (x : xs) = f x (foldr f z xs)

foldl :: (b -> a -> b) -> b -> [a] -> b
foldl _ z [] = z
foldl f z (x : xs) = foldl f (f z x) xs

-- | 'foldl' that evaluates the accumulator at each step.
foldl' :: (b -> a -> b) -> b -> [a] -> b
foldl' _ z [] = z
foldl' f z (x : xs) = let z' = f z x in z' `seq` foldl' f z' xs

foldr1, foldl1 :: (a -> a -> a) -> [a] -> a
foldr1 _ [x] = x
foldr1 f (x : xs) = f x (foldr1 f xs)
foldr1 _ [] = panic "Prelude.foldr1: empty list"
foldl1 f (x : xs) = foldl f x xs
foldl1 _ [] = panic "Prelude.foldl1: empty list"

and, or :: [Bool] -> Bool
and [] = True
and (x : xs) = x && and xs
or [] = False
or (x : xs) = x || or xs

any, all :: (a -> Bool) -> [a] -> Bool
any _ [] = False
any p (x : xs) = p x || any p xs
all _ [] = True
all p (x : xs) = p x && all p xs

sum, product :: Num a => [a] -> a
sum = foldl' (+) 0
product = foldl' (*) 1

maximum, minimum :: Ord a => [a] -> a
maximum [] = panic "Prelude.maximum: empty list"
maximum (x : xs) = foldl' max x xs
minimum [] = panic "Prelude.minimum: empty list"
minimum (x : xs) = foldl' min x xs

concat :: [[a]] -> [a]
concat [] = []
concat (xs : xss) = xs ++ concat xss

concatMap :: (a -> [b]) -> [a] -> [b]
concatMap _ [] = []
concatMap f (x : xs) = f x ++ concatMap f xs

scanl :: (b -> a -> b) -> b -> [a] -> [b]
scanl f q ls = q : case ls of
    [] -> []
    x : xs -> scanl f (f q x) xs

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 f (x : xs) = scanl f x xs
scanl1 _ [] = []

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr _ q0 [] = [q0]
scanr f q0 (x : xs) = case scanr f q0 xs of
    qs@(q : _) -> f x q : qs
    [] -> []

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ [] = []
scanr1 _ [x] = [x]
scanr1 f (x : xs) = case scanr1 f xs of
    qs@(q : _) -> f x q : qs
    [] -> []

iterate :: (a -> a) -> a -> [a]
iterate f x = x : iterate f (f x)

repeat :: a -> [a]
repeat x = let xs = x : xs in xs

replicate :: Int -> a -> [a]
replicate n x = if n <= 0 then [] else x : replicate (n - 1) x

cycle :: [a] -> [a]
cycle [] = panic "Prelude.cycle: empty list"
cycle xs = let ys = xs ++ ys in ys

take :: Int -> [a] -> [a]
take n xs = if n <= 0 then [] else case xs of
    [] -> []
    y : ys -> y : take (n - 1) ys

drop :: Int -> [a] -> [a]
drop n xs = if n <= 0 then xs else case xs of
    [] -> []
    _ : ys -> drop (n - 1) ys

splitAt :: Int -> [a] -> ([a], [a])
splitAt n xs = (take n xs, drop n xs)

takeWhile, dropWhile :: (a -> Bool) -> [a] -> [a]
takeWhile _ [] = []
takeWhile p (x : xs) = if p x then x : takeWhile p xs else []
dropWhile _ [] = []
dropWhile p l@(x : xs) = if p x then dropWhile p xs else l

span, break :: (a -> Bool) -> [a] -> ([a], [a])
span _ [] = ([], [])
span p l@(x : xs) = if p x then (let (ys, zs) = span p xs in (x : ys, zs)) else ([], l)
break p = span (not . p)

elem, notElem :: Eq a => a -> [a] -> Bool
elem _ [] = False
elem x (y : ys) = x == y || elem x ys
notElem x ys = not (elem x ys)

lookup :: Eq a => a -> [(a, b)] -> Maybe b
lookup _ [] = Nothing
lookup k ((a, b) : rest) = if k == a then Just b else lookup k rest

zip :: [a] -> [b] -> [(a, b)]
zip (a : as) (b : bs) = (a, b) : zip as bs
zip _ _ = []

zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 (a : as) (b : bs) (c : cs) = (a, b, c) : zip3 as bs cs
zip3 _ _ _ = []

zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith f (a : as) (b : bs) = f a b : zipWith f as bs
zipWith _ _ _ = []

zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 f (a : as) (b : bs) (c : cs) = f a b c : zipWith3 f as bs cs
zipWith3 _ _ _ _ = []

unzip :: [(a, b)] -> ([a], [b])
unzip ps = (map fst ps, map snd ps)

unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 ts = (map (\(a, _, _) -> a) ts, map (\(_, b, _) -> b) ts, map (\(_, _, c) -> c) ts)

-- Strings ------------------------------------------------------------------

lines :: String -> [String]
lines "" = []
-- Both halves of the cell are selectors on one pair (as in GHC's base), so a
-- line that is never read to its end does not keep the rest of the input.
lines s = cons (case break (== '\n') s of
    (l, s') -> (l, case s' of
        [] -> []
        _ : s'' -> lines s''))
  where
    cons ~(h, t) = h : t

unlines :: [String] -> String
unlines [] = []
unlines (l : ls) = l ++ '\n' : unlines ls

words :: String -> [String]
words s = case dropWhile isSpace s of
    "" -> []
    s' -> let (w, s'') = break isSpace s' in w : words s''

unwords :: [String] -> String
unwords [] = ""
unwords [w] = w
unwords (w : ws) = w ++ ' ' : unwords ws

-- | ASCII whitespace and the Latin-1 no-break space (as base's 'isSpace').
isSpace :: Char -> Bool
isSpace c = c == ' ' || (c >= '\t' && c <= '\r') || c == '\xa0'

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

-- Showing ------------------------------------------------------------------

shows :: Show a => a -> ShowS
shows = showsPrec 0

showChar :: Char -> ShowS
showChar = (:)

showString :: String -> ShowS
showString = (++)

showParen :: Bool -> ShowS -> ShowS
showParen b p = if b then showChar '(' . p . showChar ')' else p

-- | @[a,b,c]@, each element shown by the function.
showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith _ [] s = '[' : ']' : s
showListWith f (x : xs) s = '[' : f x (go xs)
  where
    go [] = ']' : s
    go (y : ys) = ',' : f y (go ys)

-- | A character as it appears in a literal (escaped where needed).
showLitChar :: Char -> ShowS
showLitChar c s
    | c > '\DEL' = '\\' : protectEsc isDigit (showInt (ordChar c)) s
    | c == '\DEL' = '\\' : 'D' : 'E' : 'L' : s
    | c >= ' ' = if c == '\\' then '\\' : '\\' : s else c : s
    | c == '\a' = '\\' : 'a' : s
    | c == '\b' = '\\' : 'b' : s
    | c == '\f' = '\\' : 'f' : s
    | c == '\n' = '\\' : 'n' : s
    | c == '\r' = '\\' : 'r' : s
    | c == '\t' = '\\' : 't' : s
    | c == '\v' = '\\' : 'v' : s
    | c == '\SO' = '\\' : 'S' : 'O' : protectEsc (== 'H') "" s
    | otherwise = '\\' : asciiName (ordChar c) ++ s

-- | Contents of a string literal: like 'showLitChar', with @"@ escaped.
showLitString :: String -> ShowS
showLitString [] s = s
showLitString ('"' : cs) s = '\\' : '"' : showLitString cs s
showLitString (c : cs) s = showLitChar c (showLitString cs s)

-- | @\\&@ between an escape and a character that would extend it.
protectEsc :: (Char -> Bool) -> String -> ShowS
protectEsc p e s = e ++ case s of
    c : _ | p c -> '\\' : '&' : s
    _ -> s

asciiName :: Int -> String
asciiName n =
    [ "NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL", "BS", "HT", "LF", "VT", "FF", "CR", "SO", "SI"
    , "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB", "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US"
    ]
        !! n

-- Reading ------------------------------------------------------------------

type ReadS a = String -> [(a, String)]

reads :: Read a => ReadS a
reads = readsPrec 0

-- | The value the whole string spells (surrounding spaces allowed); panics
-- on anything else.
read :: Read a => String -> a
read s = case readEither s of
    Right a -> a
    Left e -> panic e

readEither :: Read a => String -> Either String a
readEither s = case [a | (a, t) <- reads s, all isSpace t] of
    [a] -> Right a
    [] -> Left ("Prelude.read: no parse: " ++ s)
    _ -> Left ("Prelude.read: ambiguous parse: " ++ s)

readMaybe :: Read a => String -> Maybe a
readMaybe s = case readEither s of
    Right a -> Just a
    Left _ -> Nothing

-- | Parse a decimal integer (with optional leading '-'); panics on bad input.
readInt :: String -> Int
readInt ('-' : ds) = negate (readInt ds)
readInt ds = go 0 ds
  where
    go acc [] = acc
    go acc (c : cs) =
        let d = ordChar c - 48
         in if d < 0 || d > 9 then panic ("readInt: not a number: " ++ ds) else go (acc * 10 + d) cs

-- | @[a,b,c]@ with each element read by the parser.
readListWith :: ReadS a -> ReadS [a]
readListWith r s = case lexSpaces s of
    '[' : t -> case lexSpaces t of
        ']' : u -> [([], u)]
        _ -> [(x : xs, v) | (x, u) <- r t, (xs, v) <- rest u]
    _ -> []
  where
    rest u = case lexSpaces u of
        ']' : v -> [([], v)]
        ',' : v -> [(x : xs, w) | (x, v') <- r v, (xs, w) <- rest v']
        _ -> []

lexSpaces :: String -> String
lexSpaces = dropWhile isSpace

instance Read Int where
    readsPrec _ s = case lexSpaces s of
        '-' : t -> [(negate n, u) | (n, u) <- digits t]
        t -> digits t
      where
        digits t = case span isDigit t of
            ([], _) -> []
            (ds, u) -> [(foldl' (\a c -> a * 10 + (ordChar c - 48)) 0 ds, u)]

instance Read Bool where
    readsPrec _ s = case lexSpaces s of
        'T' : 'r' : 'u' : 'e' : t -> [(True, t)]
        'F' : 'a' : 'l' : 's' : 'e' : t -> [(False, t)]
        _ -> []

instance Read Char where
    readsPrec _ s = case lexSpaces s of
        '\'' : c : '\'' : t -> [(c, t)]
        _ -> []
    readList s = case lexSpaces s of
        '"' : t -> go t
        _ -> readListWith (readsPrec 0) s
      where
        go ('"' : t) = [([], t)]
        go ('\\' : c : t) = [(esc c : cs, u) | (cs, u) <- go t]
        go (c : t) = [(c : cs, u) | (cs, u) <- go t]
        go [] = []
        esc 'n' = '\n'
        esc 't' = '\t'
        esc 'r' = '\r'
        esc c = c

instance Read a => Read [a] where
    readsPrec _ = readList

instance Read a => Read (Maybe a) where
    readsPrec d s = case lexSpaces s of
        'N' : 'o' : 't' : 'h' : 'i' : 'n' : 'g' : t -> [(Nothing, t)]
        'J' : 'u' : 's' : 't' : t | d <= 10 -> [(Just a, u) | (a, u) <- readsPrec 11 t]
        '(' : t -> [(m, v) | (m, u) <- readsPrec 0 t, ')' : v <- [lexSpaces u]]
        _ -> []

instance (Read a, Read b) => Read (a, b) where
    readsPrec _ s = case lexSpaces s of
        '(' : t -> [((a, b), w) | (a, u) <- reads t, ',' : u' <- [lexSpaces u], (b, v) <- reads u', ')' : w <- [lexSpaces v]]
        _ -> []

-- Monads -------------------------------------------------------------------

(<$>) :: Functor f => (a -> b) -> f a -> f b
(<$>) = fmap

($>) :: Functor f => f a -> b -> f b
m $> x = fmap (\_ -> x) m

(=<<) :: Monad m => (a -> m b) -> m a -> m b
f =<< m = m >>= f

mapM :: Monad m => (a -> m b) -> [a] -> m [b]
mapM _ [] = return []
mapM f (x : xs) = f x >>= \y -> mapM f xs >>= \ys -> return (y : ys)

mapM_ :: Monad m => (a -> m b) -> [a] -> m ()
mapM_ _ [] = return ()
mapM_ f (x : xs) = f x >> mapM_ f xs

sequence :: Monad m => [m a] -> m [a]
sequence = mapM id

sequence_ :: Monad m => [m a] -> m ()
sequence_ = mapM_ id

-- Programs -----------------------------------------------------------------

-- Handles: the standard streams and files. Everything below is plain
-- Haskell over the primitives in "Lhc.Core".

stdin, stdout, stderr :: Handle
stdin = Handle 0
stdout = Handle 1
stderr = Handle 2

-- | Output streams a character at a time, so a string being written is
-- never built: the compiler fuses the loop below with whatever produces it.
-- The final empty 'Write' reports any failure.
hPutStr :: Handle -> String -> IO (Result String ())
hPutStr h s = hPutChars h s (Do (Write h []) Done)

-- | Write the characters, then continue with @k@.
hPutChars :: Handle -> String -> IO a -> IO a
hPutChars _ [] k = k
hPutChars h (c : cs) k = Do (PutChar h c) (\_ -> hPutChars h cs k)

hGetLine :: Handle -> IO (Result String String)
hGetLine h = Do (ReadLine h) Done

-- | The rest of the handle's contents.
hGetContents :: Handle -> IO (Result String String)
hGetContents h = Do (ReadAll h) Done

hClose :: Handle -> IO (Result String ())
hClose h = Do (Close h) Done

openFile, createFile, openAppend :: String -> IO (Result String Handle)
openFile p = Do (OpenRead p) Done
createFile p = Do (OpenWrite p) Done
openAppend p = Do (OpenAppend p) Done

-- | Output to the standard streams cannot usefully fail; errors are ignored.
putStr, putStrLn, eputStr, eputStrLn :: String -> IO ()
putStr s = hPutChars stdout s (Done ())
putStrLn s = putStr (s ++ "\n")
eputStr s = hPutChars stderr s (Done ())
eputStrLn s = eputStr (s ++ "\n")

putChar :: Char -> IO ()
putChar c = Do (PutChar stdout c) Done

print :: Show a => a -> IO ()
print x = putStrLn (show x)

-- | A line of standard input ("" at the end of input).
getLine :: IO String
getLine = Do (ReadLine stdin) (\r -> Done (fromResult "" r))

-- | The rest of standard input.
getContents :: IO String
getContents = Do (ReadAll stdin) (\r -> Done (fromResult "" r))

-- | Run a function over standard input, writing its result.
interact :: (String -> String) -> IO ()
interact f = getContents >>= \s -> putStr (f s)

readLn :: Read a => IO a
readLn = fmap read getLine

getArgs :: IO [String]
getArgs = Do GetArgs Done

readFile :: String -> IO (Result String String)
readFile p = do
    r <- openFile p
    case r of
        Err e -> return (Err e)
        Ok h -> do
            s <- hGetContents h
            _ <- hClose h
            return s

writeFile, appendFile :: String -> String -> IO (Result String ())
writeFile p s = createFile p >>= writeAll s
appendFile p s = openAppend p >>= writeAll s

writeAll :: String -> Result String Handle -> IO (Result String ())
writeAll _ (Err e) = return (Err e)
writeAll s (Ok h) = do
    w <- hPutStr h s
    c <- hClose h
    return (w >>= \_ -> c)

fromResult :: a -> Result e a -> a
fromResult _ (Ok a) = a
fromResult d (Err _) = d
