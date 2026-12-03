{- | Operations on lists, beyond the Prelude's. Sorting is a stable merge
sort; the set-like functions ('nub', 'union', ...) are quadratic, as in
base.
-}
module Data.List (
    -- * The Prelude's
    map,
    (++),
    filter,
    head,
    last,
    tail,
    init,
    null,
    length,
    (!!),
    reverse,
    foldr,
    foldl,
    foldl',
    foldr1,
    foldl1,
    and,
    or,
    any,
    all,
    sum,
    product,
    maximum,
    minimum,
    concat,
    concatMap,
    scanl,
    scanl1,
    scanr,
    scanr1,
    iterate,
    repeat,
    replicate,
    cycle,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    span,
    break,
    elem,
    notElem,
    lookup,
    zip,
    zip3,
    zipWith,
    zipWith3,
    unzip,
    unzip3,
    lines,
    words,
    unlines,
    unwords,

    -- * More
    singleton,
    uncons,
    unsnoc,
    intersperse,
    intercalate,
    transpose,
    subsequences,
    permutations,
    foldl1',
    scanl',
    iterate',
    unfoldr,
    mapAccumL,
    mapAccumR,
    dropWhileEnd,
    stripPrefix,
    group,
    groupBy,
    inits,
    tails,
    isPrefixOf,
    isSuffixOf,
    isInfixOf,
    isSubsequenceOf,
    find,
    partition,
    elemIndex,
    elemIndices,
    findIndex,
    findIndices,
    zip4,
    zipWith4,
    nub,
    nubBy,
    delete,
    deleteBy,
    (\\),
    union,
    unionBy,
    intersect,
    intersectBy,
    insert,
    insertBy,
    sort,
    sortBy,
    sortOn,
    maximumBy,
    minimumBy,
    genericLength,
) where

infix 5 \\

singleton :: a -> [a]
singleton x = [x]

uncons :: [a] -> Maybe (a, [a])
uncons [] = Nothing
uncons (x : xs) = Just (x, xs)

unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc xs = Just (init xs, last xs)

intersperse :: a -> [a] -> [a]
intersperse _ [] = []
intersperse sep (x : xs) = x : go xs
  where
    go [] = []
    go (y : ys) = sep : y : go ys

intercalate :: [a] -> [[a]] -> [a]
intercalate _ [] = []
intercalate _ [x] = x
intercalate sep (x : xs) = x ++ sep ++ intercalate sep xs

transpose :: [[a]] -> [[a]]
transpose [] = []
transpose ([] : xss) = transpose xss
transpose ((x : xs) : xss) = (x : [h | (h : _) <- xss]) : transpose (xs : [t | (_ : t) <- xss])

subsequences :: [a] -> [[a]]
subsequences xs = [] : nonEmpty xs
  where
    nonEmpty [] = []
    nonEmpty (y : ys) = [y] : foldr (\s r -> s : (y : s) : r) [] (nonEmpty ys)

-- | In base's order (the input first).
permutations :: [a] -> [[a]]
permutations xs0 = xs0 : perms xs0 []
  where
    perms [] _ = []
    perms (t : ts) is' = foldr interleave (perms ts (t : is')) (permutations is')
      where
        interleave xs r = let (_, zs) = interleave' id xs r in zs
        interleave' _ [] r = (ts, r)
        interleave' f (y : ys) r =
            let (us, zs) = interleave' (f . (y :)) ys r
             in (y : us, f (t : y : us) : zs)

foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' f (x : xs) = foldl' f x xs
foldl1' _ [] = panic "Data.List.foldl1': empty list"

scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' f q ls = q `seq` (q : case ls of
    [] -> []
    x : xs -> scanl' f (f q x) xs)

iterate' :: (a -> a) -> a -> [a]
iterate' f x = x `seq` (x : iterate' f (f x))

unfoldr :: (b -> Maybe (a, b)) -> b -> [a]
unfoldr f b = case f b of
    Nothing -> []
    Just (a, b') -> a : unfoldr f b'

mapAccumL :: (s -> a -> (s, b)) -> s -> [a] -> (s, [b])
mapAccumL _ s [] = (s, [])
mapAccumL f s (x : xs) = (s'', y : ys)
  where
    (s', y) = f s x
    (s'', ys) = mapAccumL f s' xs

mapAccumR :: (s -> a -> (s, b)) -> s -> [a] -> (s, [b])
mapAccumR _ s [] = (s, [])
mapAccumR f s (x : xs) = (s'', y : ys)
  where
    (s'', y) = f s' x
    (s', ys) = mapAccumR f s xs

dropWhileEnd :: (a -> Bool) -> [a] -> [a]
dropWhileEnd p = foldr (\x r -> if p x && null r then [] else x : r) []

stripPrefix :: Eq a => [a] -> [a] -> Maybe [a]
stripPrefix [] ys = Just ys
stripPrefix (x : xs) (y : ys) = if x == y then stripPrefix xs ys else Nothing
stripPrefix _ [] = Nothing

group :: Eq a => [a] -> [[a]]
group = groupBy (==)

groupBy :: (a -> a -> Bool) -> [a] -> [[a]]
groupBy _ [] = []
groupBy eq (x : xs) = let (ys, zs) = span (eq x) xs in (x : ys) : groupBy eq zs

inits :: [a] -> [[a]]
inits xs = [] : case xs of
    [] -> []
    y : ys -> map (y :) (inits ys)

tails :: [a] -> [[a]]
tails xs = xs : case xs of
    [] -> []
    _ : ys -> tails ys

isPrefixOf, isSuffixOf, isInfixOf, isSubsequenceOf :: Eq a => [a] -> [a] -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
isSuffixOf a b = reverse a `isPrefixOf` reverse b
isInfixOf needle hay = any (isPrefixOf needle) (tails hay)
isSubsequenceOf [] _ = True
isSubsequenceOf _ [] = False
isSubsequenceOf a@(x : xs) (y : ys) = if x == y then isSubsequenceOf xs ys else isSubsequenceOf a ys

find :: (a -> Bool) -> [a] -> Maybe a
find _ [] = Nothing
find p (x : xs) = if p x then Just x else find p xs

partition :: (a -> Bool) -> [a] -> ([a], [a])
partition p xs = (filter p xs, filter (not . p) xs)

elemIndex :: Eq a => a -> [a] -> Maybe Int
elemIndex x = findIndex (== x)

elemIndices :: Eq a => a -> [a] -> [Int]
elemIndices x = findIndices (== x)

findIndex :: (a -> Bool) -> [a] -> Maybe Int
findIndex p = go 0
  where
    go _ [] = Nothing
    go i (x : xs) = if p x then Just i else go (i + 1) xs

findIndices :: (a -> Bool) -> [a] -> [Int]
findIndices p = go 0
  where
    go _ [] = []
    go i (x : xs) = if p x then i : go (i + 1) xs else go (i + 1) xs

zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 = zipWith4 (,,,)

zipWith4 :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4 f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4 f as bs cs ds
zipWith4 _ _ _ _ _ = []

nub :: Eq a => [a] -> [a]
nub = nubBy (==)

nubBy :: (a -> a -> Bool) -> [a] -> [a]
nubBy eq l = go l []
  where
    go [] _ = []
    go (y : ys) seen = if any (eq y) seen then go ys seen else y : go ys (y : seen)

delete :: Eq a => a -> [a] -> [a]
delete = deleteBy (==)

deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy _ _ [] = []
deleteBy eq x (y : ys) = if eq x y then ys else y : deleteBy eq x ys

(\\) :: Eq a => [a] -> [a] -> [a]
xs \\ ys = foldl (flip delete) xs ys

union :: Eq a => [a] -> [a] -> [a]
union = unionBy (==)

unionBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
unionBy eq xs ys = xs ++ foldl (flip (deleteBy eq)) (nubBy eq ys) xs

intersect :: Eq a => [a] -> [a] -> [a]
intersect = intersectBy (==)

intersectBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
intersectBy _ [] _ = []
intersectBy _ _ [] = []
intersectBy eq xs ys = [x | x <- xs, any (eq x) ys]

insert :: Ord a => a -> [a] -> [a]
insert = insertBy compare

insertBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy _ x [] = [x]
insertBy cmp x ys@(y : ys') = case cmp x y of
    GT -> y : insertBy cmp x ys'
    _ -> x : ys

sort :: Ord a => [a] -> [a]
sort = sortBy compare

-- | Sort by a key, computing it once per element.
sortOn :: Ord b => (a -> b) -> [a] -> [a]
sortOn f xs = map snd (sortBy (\a b -> compare (fst a) (fst b)) (map (\x -> let y = f x in y `seq` (y, x)) xs))

-- | Stable merge sort: ascending and descending runs, then pairwise merges.
sortBy :: (a -> a -> Ordering) -> [a] -> [a]
sortBy cmp = mergeAll . sequences
  where
    sequences (a : b : xs) = case cmp a b of
        GT -> descending b [a] xs
        _ -> ascending b (\ys -> a : ys) xs
    sequences xs = [xs]

    descending a as (b : bs) | GT <- cmp a b = descending b (a : as) bs
    descending a as bs = (a : as) : sequences bs

    ascending a as (b : bs) | GT <- cmp a b = let ys = as [a] in ys `seq` (ys : sequences (b : bs))
    ascending a as (b : bs) = ascending b (\ys -> as (a : ys)) bs
    ascending a as bs = let ys = as [a] in ys `seq` (ys : sequences bs)

    mergeAll [x] = x
    mergeAll xs = mergeAll (mergePairs xs)

    mergePairs (a : b : xs) = let x = merge a b in x `seq` (x : mergePairs xs)
    mergePairs xs = xs

    merge as@(a : as') bs@(b : bs') = case cmp a b of
        GT -> b : merge as bs'
        _ -> a : merge as' bs
    merge [] bs = bs
    merge as [] = as

maximumBy, minimumBy :: (a -> a -> Ordering) -> [a] -> a
maximumBy _ [] = panic "Data.List.maximumBy: empty list"
maximumBy cmp (x : xs) = foldl' (\a b -> case cmp a b of GT -> a; _ -> b) x xs
minimumBy _ [] = panic "Data.List.minimumBy: empty list"
minimumBy cmp (x : xs) = foldl' (\a b -> case cmp a b of GT -> b; _ -> a) x xs

genericLength :: Num n => [a] -> n
genericLength = foldl' (\n _ -> n + 1) 0

