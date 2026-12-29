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
run f (s0, x) = (s1, y) where
    (ds0, y) = f (s0, x)
    s1 = M.union ds0 s0

peek :: Ord k => k -> Action k v a v
peek k (s, _) = (M.empty, s ! k)

poke :: Ord k => k -> Action k v v ()
poke k (_, x) = (M.singleton k x, ())

poke2 :: Ord k => k -> v -> Action k v a ()
poke2 k x (s, _) = (M.singleton k x, ())

exists :: Ord k => k -> Action k v a Bool
exists k (s, _) = (M.empty, M.member k s)

peek2 :: Ord k => k -> v -> Action k v a v
peek2 k def (s, _) = (M.empty, M.findWithDefault def k s)

peeki :: Ord k => Action k v a k -> Action k v a v
peeki getKey (s, x) = (ds, s ! k) where
    (ds, k) = getKey (s, x)

pokei :: Ord k => Action k v v k -> Action k v v ()
pokei getKey (s, x) = (M.union (M.singleton k x) ds, ()) where
    (ds, k) = getKey (s, x)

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
after g f (s0, x) = (M.union ds1 ds0, z) where
    (ds0, y) = f (s0, x)
    s1 = M.union ds0 s0
    (ds1, z) = g (s1, y)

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
merge2 op f g (s0, x) = (M.union ds1 ds0, op y z) where
    (ds0, y) = f (s0, x)
    s1 = M.union ds0 s0
    (ds1, z) = g (s1, x)

mergeN :: Ord k => [Action k v t a] -> Action k v t [a]
mergeN actions = foldr (merge2 (:)) (load []) actions

call :: Action k v a b -> Action k v a b
call p (s0, x) = (M.empty, y) where
    (_, y) = p (s0, x)

callN :: Ord k => [Action k v t a] -> Action k v t [a]
callN actions = mergeN (map call actions)

sequential :: Ord k => [Action k v a a] -> Action k v a a
sequential = foldr (#>) nop

hiding
    :: Ord k
    => [k]
    -> Action k v a b
    -> Action k v a b
hiding ks action (s0, x) = (M.withoutKeys ds (S.fromList ks), y) where
    (ds, y) = action (s0, x)

keeping
    :: Ord k
    => [k]
    -> Action k v a b
    -> Action k v a b
keeping ks action (s0, x) = (M.restrictKeys ds (S.fromList ks), y) where
    (ds, y) = action (s0, x)

branch
    :: Ord k
    => Action k v a Bool
    -> Action k v a b
    -> Action k v a b
    -> Action k v a b
branch c p q (s0, x) = (M.union ds1 ds0, y) where
    (ds0, b) = c (s0, x)
    s1 = M.union ds0 s0
    r = if b then p else q
    (ds1, y) = r (s1, x)

while
    :: Ord k
    => Action k v a Bool
    -> Action k v a a
    -> Action k v a a
while c body =
    let loop = branch c (body #> loop) nop
    in loop

