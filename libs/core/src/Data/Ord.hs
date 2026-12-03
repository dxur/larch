-- | Orderings.
module Data.Ord (Ord (..), Ordering (..), comparing, Down (..), getDown, clamp) where

-- | The reverse order: @sortOn Down@ sorts largest first.
newtype Down a = Down a

getDown :: Down a -> a
getDown (Down a) = a

instance Eq a => Eq (Down a) where
    Down a == Down b = a == b
instance Ord a => Ord (Down a) where
    compare (Down a) (Down b) = compare b a
instance Show a => Show (Down a) where
    showsPrec d (Down a) s = showParen (d > 10) (showString "Down " . showsPrec 11 a) s

-- | @clamp (lo, hi) x@: @x@ limited to the range.
clamp :: Ord a => (a, a) -> a -> a
clamp (lo, hi) x = min hi (max lo x)
