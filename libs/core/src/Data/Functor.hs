-- | Functors.
module Data.Functor (Functor (..), (<$>), ($>), (<&>), void) where

import Control.Monad (void)

infixl 1 <&>

(<&>) :: Functor f => f a -> (a -> b) -> f b
m <&> f = fmap f m
