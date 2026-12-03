-- | Values with two possibilities.
module Data.Either (
    Either (..),
    either,
    lefts,
    rights,
    isLeft,
    isRight,
    fromLeft,
    fromRight,
    partitionEithers,
) where

lefts :: [Either a b] -> [a]
lefts [] = []
lefts (Left a : es) = a : lefts es
lefts (Right _ : es) = lefts es

rights :: [Either a b] -> [b]
rights [] = []
rights (Right b : es) = b : rights es
rights (Left _ : es) = rights es

isLeft, isRight :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
isRight e = not (isLeft e)

fromLeft :: a -> Either a b -> a
fromLeft _ (Left a) = a
fromLeft d _ = d

fromRight :: b -> Either a b -> b
fromRight _ (Right b) = b
fromRight d _ = d

partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers es = (lefts es, rights es)
