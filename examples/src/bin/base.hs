module Main where

-- The standard library, checked against GHC's: this program is ordinary
-- Haskell, and its output is the same under runghc.

import Control.Monad
import Data.Char
import Data.Either
import Data.Function
import Data.List
import Data.Maybe
import Data.Ord
import System.Environment

data Shape = Circle Int | Rect Int Int

instance Show Shape where
    showsPrec d (Circle r) = showParen (d > 10) (showString "Circle " . showsPrec 11 r)
    showsPrec d (Rect w h) = showParen (d > 10) (showString "Rect " . showsPrec 11 w . showChar ' ' . showsPrec 11 h)

area :: Shape -> Int
area (Circle r) = 3 * r * r
area (Rect w h) = w * h

collatz :: Int -> Int
collatz = length . takeWhile (/= 1) . iterate step
  where
    step n = if even n then n `div` 2 else 3 * n + 1

safeDiv :: Int -> Int -> Either String Int
safeDiv _ 0 = Left "divide by zero"
safeDiv a b = Right (a `div` b)

main :: IO ()
main = do
    args <- getArgs
    let k = length args
        xs = enumFromTo 1 (10 + k) :: [Int]
    -- Prelude lists
    print (sum xs, product (take 5 xs), maximum xs, minimum xs)
    print (filter even xs, map (* 2) (take 3 xs))
    print (foldr (:) [] "abc", foldl (flip (:)) [] "abc")
    print (reverse xs, last xs, init (take 4 xs), null xs, xs !! 3)
    print (zip xs "hello", unzip [(1, 'a'), (2, 'b')])
    print (zipWith3 (\a b c -> a + b * c) xs xs xs)
    print (takeWhile (< 4) xs, dropWhile (< 9) xs, span odd xs, break (> 3) xs)
    print (splitAt 3 xs, replicate 3 'x', concat [[1], [2, 3]], concatMap show xs)
    print (and [], or [True, False], any (> 11) xs, all (> 0) xs, elem 3 xs, notElem 3 xs)
    print (lookup 2 (zip xs "abc"), lookup 9 [(1, "x")])
    print (scanl (+) 0 (take 5 xs), scanl1 max [3, 1, 4, 1, 5], scanr (+) 0 [1, 2, 3], scanr1 (+) [1, 2, 3])
    print (take 7 (cycle [1, 2, 3]), take 3 (repeat 'z'), take 5 (iterate (* 2) 1))
    print (words "  hello   world \n again", unwords ["a", "b"], lines "one\ntwo\n\nthree", unlines ["x", "y"])
    -- Numbers
    print (map (`div` 3) [-7, 7], map (`mod` 3) [-7, 7], map (`quot` 3) [-7, 7], map (`rem` 3) [-7, 7])
    print (divMod (-7) 2, quotRem (-7) 2, gcd 12 18, lcm 4 6, 2 ^ 10, abs (-3), signum (-3), negate 5)
    print (minBound :: Int, maxBound :: Int, collatz 27, subtract 3 10, until (> 100) (* 2) 1)
    print (succ 'a', pred 10, fromEnum 'A', toEnum 66 :: Char, enumFromThenTo 1 3 11, enumFromThenTo 10 7 0)
    print (enumFromTo 'a' 'e', enumFromTo minBound (maxBound :: Bool), compare 1 2, compare "b" "a", max "ab" "b")
    -- Show and Read
    print (Just (-3), [Left 1, Right "x"], (Just (Just 2), Nothing :: Maybe Int), Circle 2, [Rect 1 (-2)])
    print ("quote\"back\\slash\ttab\1234\&5\SO\&H", 'x', '\'', '\n', "\200", ())
    print (show 12, show (-5), shows 3 "!", read "42" + 1, read " [1, 2,3] " :: [Int])
    print (read "(7,True)" :: (Int, Bool), read "Just 5" :: Maybe Int, reads "12abc" :: [(Int, String)])
    print (LT, EQ <> GT, compare (Down 3) (Down 4), mconcat ["ab", "cd"], mempty :: String)
    -- Data.List
    print (sort [5, 2, 8, 1, 9, 3], sortBy (comparing negate) [5, 2, 8], sortOn snd [(1, 'c'), (2, 'a'), (3, 'b')])
    print (nub [1, 1, 2, 3, 2], group "aabccc", groupBy ((==) `on` (`div` 10)) [1, 5, 12, 18, 25])
    print (intercalate ", " ["a", "b", "c"], intersperse '-' "abc", transpose ["abc", "de", "f"])
    print (isPrefixOf "ab" "abc", isSuffixOf "bc" "abc", isInfixOf "zz" "abc", stripPrefix "foo" "foobar")
    print (partition even xs, find (> 4) xs, findIndex (> 4) xs, elemIndex 'c' "abcd", elemIndices 1 [1, 2, 1])
    print (inits "abc", tails "abc", subsequences [1, 2, 3], permutations [1, 2, 3])
    print (insert 4 [1, 3, 5, 7], delete 3 [1, 3, 2, 3], [1, 2, 3, 4] \\ [2, 4], union [1, 2] [2, 3], intersect [1, 2, 3] [2, 3, 4])
    print (unfoldr (\n -> if n > 60 then Nothing else Just (n, n * 2)) 1, mapAccumL (\a x -> (a + x, a * x)) 0 [1, 2, 3])
    print (foldl' (+) 0 xs, dropWhileEnd isSpace "hi  ", maximumBy (comparing snd) [(1, 'b'), (2, 'z'), (3, 'a')], zip3 [1, 2] "ab" [True, False])
    print (uncons [1, 2], uncons "", genericLength "four" :: Int, singleton 'q', isSubsequenceOf "ace" "abcde")
    -- Data.Char, Maybe, Either
    print (map toUpper "Hello, World!", map toLower "ABC", filter isAlpha "a1b2", map digitToInt "fF9", intToDigit 11)
    print (ord 'a', chr 98, isPunctuation '!', isSymbol '+', isHexDigit 'g', isAlphaNum '_')
    print (mapMaybe (\x -> if x > 2 then Just (x * x) else Nothing) [1, 2, 3, 4], catMaybes [Just 1, Nothing, Just 3])
    print (fromMaybe 0 Nothing, maybe "none" show (Just 3), fromJust (Just 'j'), isJust (Just 1), listToMaybe [9, 8], maybeToList (Nothing :: Maybe Int))
    print (partitionEithers [Left 'a', Right 1, Left 'b', Right 2], either length negate (Left "abc" :: Either String Int), lefts [Left 1, Right 'x'])
    print (mapM (safeDiv 100) [1, 2, 5], mapM (safeDiv 100) [1, 0], sequence [Just 1, Just 2], traverse' Just [1, 2])
    -- Functor / Applicative / Monad
    print (fmap (+ 1) (Just 2), (+ 1) <$> [1, 2], Just (+ 3) <*> Just 4, pure 5 :: [Int], [(+ 1), (* 10)] <*> [1, 2])
    print ([1, 2] >>= \x -> [x, x * 10], Just 3 >>= \x -> if x > 2 then Just (x * 2) else Nothing, join [[1], [2, 3]])
    print (do { x <- [1, 2, 3]; y <- "ab"; return (x, y) }, liftA2 (+) (Just 1) (Just 2), zipWith ($) [succ, pred] [10, 20])
    print (foldM (\acc x -> if x > 0 then Just (acc + x) else Nothing) 0 [1, 2, 3], replicateM 2 "ab", filterM (const [True, False]) [1, 2])
    forM_ (zip (enumFrom (1 :: Int)) ["one", "two"]) $ \(i, s) -> putStrLn (show i ++ ": " ++ s)
    when (k > 0) (putStrLn "with arguments")
    unless (k > 0) (putStrLn "without arguments")
    rs <- mapM (\x -> return (x * 2)) (take 3 xs)
    print rs
    print (sum (map area [Circle 1, Rect 2 3]))
  where
    traverse' f = mapM f
