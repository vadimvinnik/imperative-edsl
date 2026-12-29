module ImperativeEdsl
    ( Store
    , Action
    , initial
    , run
    , peek
    , poke
    , poke2
    , exists
    , peek2
    , peeki
    , pokei
    , load
    , dip1
    , nop
    , ignore
    , after
    , (#>)
    , (<#)
    , merge2
    , mergeN
    , call
    , callN
    , sequential
    , hiding
    , keeping
    , branch
    , while
) where

import qualified Data.Map as M (Map, empty, member, findWithDefault, singleton, union, withoutKeys, restrictKeys)
import Data.Map ((!))
import qualified Data.Set as S (Set, fromList)

type Store k v a = (M.Map k v, a)
type Action k v a b = Store k v a -> Store k v b

initial :: Store k v ()
initial = (M.empty, ())

run
    :: Ord k
    => Action k v a b
    -> Store k v a
    -> Store k v b
run f (m0, x) = (m1, y) where
    (d0, y) = f (m0, x)
    m1 = M.union d0 m0

peek :: Ord k => k -> Action k v a v
peek k (m, _) = (M.empty, m ! k)

poke :: Ord k => k -> Action k v v ()
poke k (_, x) = (M.singleton k x, ())

poke2 :: Ord k => k -> v -> Action k v a ()
poke2 k v (m, _) = (M.singleton k v, ())

exists :: Ord k => k -> Action k v a Bool
exists k (m, _) = (M.empty, M.member k m)

peek2 :: Ord k => k -> v -> Action k v a v
peek2 k v0 (m, _) = (M.empty, M.findWithDefault v0 k m)

peeki :: Ord k => Action k v a k -> Action k v a v
peeki getKey (m, x) = (d, m ! k) where
    (d, k) = getKey (m, x)

pokei :: Ord k => Action k v v k -> Action k v v ()
pokei getKey (m, x) = (M.union (M.singleton k x) d, ()) where
    (d, k) = getKey (m, x)

load :: a -> Action k v t a
load x = dip1 (const x)

dip1 :: (a -> b) -> Action k v a b
dip1 f (_, x) = (M.empty, f x)

nop :: Action k v a a
nop = dip1 id

ignore :: Action k v a ()
ignore = load ()

after
    :: Ord k
    => Action k v b c
    -> Action k v a b
    -> Action k v a c
after g f (m0, x) = (M.union d1 d0, z) where
    (d0, y) = f (m0, x)
    m1 = M.union d0 m0
    (d1, z) = g (m1, y)

infixl 1 #>
(#>)
    :: Ord k
    => Action k v a b
    -> Action k v b c
    -> Action k v a c
f #> g = after g f

infixr 1 <#
(<#)
    :: Ord k
    => Action k v b c
    -> Action k v a b
    -> Action k v a c
g <# f = after g f

merge2
    :: Ord k
    => (a -> b -> c)
    -> Action k v t a
    -> Action k v t b
    -> Action k v t c
merge2 op f g (m0, x) = (M.union d1 d0, op y z) where
    (d0, y) = f (m0, x)
    m1 = M.union d0 m0
    (d1, z) = g (m1, x)

mergeN :: Ord k => [Action k v t a] -> Action k v t [a]
mergeN ps = foldr (merge2 (:)) (load []) ps

call :: Action k v a b -> Action k v a b
call p (m0, x) = (M.empty, y) where
    (_, y) = p (m0, x)

callN :: Ord k => [Action k v t a] -> Action k v t [a]
callN ps = mergeN (map call ps)

sequential :: Ord k => [Action k v a a] -> Action k v a a
sequential = foldr (#>) nop

hiding
    :: Ord k
    => [k]
    -> Action k v a b
    -> Action k v a b
hiding ks p (m0, x) = (M.withoutKeys d (S.fromList ks), y) where
    (d, y) = p (m0, x)

keeping
    :: Ord k
    => [k]
    -> Action k v a b
    -> Action k v a b
keeping ks p (m0, x) = (M.restrictKeys d (S.fromList ks), y) where
    (d, y) = p (m0, x)

branch
    :: Ord k
    => Action k v a Bool
    -> Action k v a b
    -> Action k v a b
    -> Action k v a b
branch c p q (m0, x) = (M.union d1 d0, y) where
    (d0, b) = c (m0, x)
    m1 = M.union d0 m0
    r = if b then p else q
    (d1, y) = r (m1, x)

while
    :: Ord k
    => Action k v a Bool
    -> Action k v a a
    -> Action k v a a
while c p =
    let w = branch c (p #> w) nop
    in w

