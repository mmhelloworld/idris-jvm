module Libraries.Data.NameIndex

import Core.Name

import Libraries.Data.IntMap
import Libraries.Data.NameMap

%default total

-- A map from names to positions, for looking up full names in the context.
-- That is done for every name read from a TTC file and for every reference
-- which is not resolved yet, and the context holds all the names of all the
-- imported modules. Finding a name in a map ordered by names takes a string
-- comparison at each level of the tree, so instead the names are found by
-- their hash, with the names that share a hash kept together.

hashString : Int -> String -> Int
hashString h str = go h 0
  where
    len : Int
    len = prim__strLength str

    go : Int -> Int -> Int
    go h i
        = if i >= len
             then h
             else go (h * 31 + cast (assert_total (prim__strIndex str i)))
                     (assert_smaller i (i + 1))

hashIdents : Int -> List String -> Int
hashIdents h [] = h
hashIdents h (x :: xs) = hashIdents (hashString (h * 31 + 7) x) xs

hashUserName : Int -> UserName -> Int
hashUserName h (Basic x) = hashString h x
hashUserName h (Field x) = hashString (h * 31 + 1) x
hashUserName h Underscore = h * 31 + 2

-- Names which are equal have the same hash, so this only uses what `==` on
-- names looks at.
hashName : Int -> Name -> Int
hashName h (NS ns n) = hashName (hashIdents h (unsafeUnfoldNamespace ns)) n
hashName h (UN x) = hashUserName h x
hashName h (MN x i) = hashString (h * 31 + i) x
hashName h (PV n i) = hashName (h * 31 + i) n
hashName h (DN _ n) = hashName h n
hashName h (Nested (x, y) n) = hashName ((h * 31 + x) * 31 + y) n
hashName h (CaseBlock x i) = hashString (h * 31 + i) x
hashName h (WithBlock x i) = hashString (h * 31 + i) x
hashName h (Resolved i) = h * 31 + i

-- The names with the same hash
data Bucket : Type where
  One : Name -> Int -> Bucket
  More : Name -> Int -> Bucket -> Bucket

find : Name -> Bucket -> Maybe Int
find n (One n' i) = if n == n' then Just i else Nothing
find n (More n' i rest) = if n == n' then Just i else find n rest

replace : Name -> Int -> Bucket -> Maybe Bucket
replace n i (One n' _) = if n == n' then Just (One n i) else Nothing
replace n i (More n' i' rest)
    = if n == n'
         then Just (More n i rest)
         else More n' i' <$> replace n i rest

export
data NameIndex : Type where
  MkNameIndex : IntMap Bucket -> NameIndex

export
empty : NameIndex
empty = MkNameIndex empty

export
lookup : Name -> NameIndex -> Maybe Int
lookup n (MkNameIndex m)
    = case lookup (hashName 5381 n) m of
           Nothing => Nothing
           Just b => find n b

export
insert : Name -> Int -> NameIndex -> NameIndex
insert n i (MkNameIndex m)
    = let h = hashName 5381 n in
      case lookup h m of
           Nothing => MkNameIndex (insert h (One n i) m)
           Just b => case replace n i b of
                          Nothing => MkNameIndex (insert h (More n i b) m)
                          Just b' => MkNameIndex (insert h b' m)

-- The position of a name, or the index with the name added at the given
-- position when it has none.
export
lookupOrInsert : Name -> Int -> NameIndex -> Either Int NameIndex
lookupOrInsert n i (MkNameIndex m)
    = let h = hashName 5381 n in
      case lookup h m of
           Nothing => Right (MkNameIndex (insert h (One n i) m))
           Just b => case find n b of
                          Nothing => Right (MkNameIndex (insert h (More n i b) m))
                          Just i' => Left i'

-- The names in order, for the few places that list them.
export
toNameMap : NameIndex -> NameMap Int
toNameMap (MkNameIndex m) = foldl add empty (values m)
  where
    add : NameMap Int -> Bucket -> NameMap Int
    add acc (One n i) = insert n i acc
    add acc (More n i rest) = add (insert n i acc) rest

-- The same for the roots of names: the context keeps the possible full names
-- of each root, and adds to them for every name that is added to it.
namespace Root
  data RootBucket : Type -> Type where
    One : UserName -> v -> RootBucket v
    More : UserName -> v -> RootBucket v -> RootBucket v

  find : UserName -> RootBucket v -> Maybe v
  find n (One n' val) = if n == n' then Just val else Nothing
  find n (More n' val rest) = if n == n' then Just val else find n rest

  replace : UserName -> v -> RootBucket v -> Maybe (RootBucket v)
  replace n val (One n' _) = if n == n' then Just (One n val) else Nothing
  replace n val (More n' val' rest)
      = if n == n'
           then Just (More n val rest)
           else More n' val' <$> replace n val rest

  export
  data RootIndex : Type -> Type where
    MkRootIndex : IntMap (RootBucket v) -> RootIndex v

  export
  empty : RootIndex v
  empty = MkRootIndex empty

  export
  lookup : UserName -> RootIndex v -> Maybe v
  lookup n (MkRootIndex m)
      = case lookup (hashUserName 5381 n) m of
             Nothing => Nothing
             Just b => find n b

  export
  insert : UserName -> v -> RootIndex v -> RootIndex v
  insert n val (MkRootIndex m)
      = let h = hashUserName 5381 n in
        case lookup h m of
             Nothing => MkRootIndex (insert h (One n val) m)
             Just b => case replace n val b of
                            Nothing => MkRootIndex (insert h (More n val b) m)
                            Just b' => MkRootIndex (insert h b' m)
