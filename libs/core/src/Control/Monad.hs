-- | Monadic combinators.
module Control.Monad (
    Functor (..),
    Applicative (..),
    Monad (..),
    MonadFail (..),
    mapM,
    mapM_,
    forM,
    forM_,
    sequence,
    sequence_,
    (=<<),
    (>=>),
    (<=<),
    forever,
    void,
    join,
    when,
    unless,
    replicateM,
    replicateM_,
    foldM,
    foldM_,
    zipWithM,
    zipWithM_,
    filterM,
    liftM,
    liftM2,
    ap,
) where

infixr 1 >=>, <=<

forM :: Monad m => [a] -> (a -> m b) -> m [b]
forM xs f = mapM f xs

forM_ :: Monad m => [a] -> (a -> m b) -> m ()
forM_ xs f = mapM_ f xs

(>=>) :: Monad m => (a -> m b) -> (b -> m c) -> a -> m c
(f >=> g) x = f x >>= g

(<=<) :: Monad m => (b -> m c) -> (a -> m b) -> a -> m c
(g <=< f) x = f x >>= g

forever :: Monad m => m a -> m b
forever m = m >> forever m

void :: Functor f => f a -> f ()
void m = fmap (\_ -> ()) m

join :: Monad m => m (m a) -> m a
join mm = mm >>= id

when, unless :: Monad m => Bool -> m () -> m ()
when b m = if b then m else return ()
unless b m = if b then return () else m

replicateM :: Monad m => Int -> m a -> m [a]
replicateM n m = if n <= 0 then return [] else m >>= \x -> replicateM (n - 1) m >>= \xs -> return (x : xs)

replicateM_ :: Monad m => Int -> m a -> m ()
replicateM_ n m = if n <= 0 then return () else m >> replicateM_ (n - 1) m

foldM :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldM _ z [] = return z
foldM f z (x : xs) = f z x >>= \z' -> foldM f z' xs

foldM_ :: Monad m => (b -> a -> m b) -> b -> [a] -> m ()
foldM_ f z xs = foldM f z xs >> return ()

zipWithM :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequence (zipWith f xs ys)

zipWithM_ :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = sequence_ (zipWith f xs ys)

filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM _ [] = return []
filterM p (x : xs) = p x >>= \keep -> filterM p xs >>= \ys -> return (if keep then x : ys else ys)

liftM :: Monad m => (a -> b) -> m a -> m b
liftM f m = m >>= \a -> return (f a)

liftM2 :: Monad m => (a -> b -> c) -> m a -> m b -> m c
liftM2 f ma mb = ma >>= \a -> mb >>= \b -> return (f a b)

ap :: Monad m => m (a -> b) -> m a -> m b
ap mf ma = mf >>= \f -> ma >>= \a -> return (f a)
