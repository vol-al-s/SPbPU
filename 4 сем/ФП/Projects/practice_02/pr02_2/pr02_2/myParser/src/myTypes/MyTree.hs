module MyTypes.MyTree ( MyTree(..)) where

import qualified Data.Foldable as FO
import qualified Data.Monoid as M
import qualified Control.Applicative as A

data MyTree a = Leaf a
            | Node a (MyTree a) (MyTree a)
            deriving (Show, Eq, Read)

instance Functor MyTree where
    fmap f (Leaf x) = Leaf (f x)
    fmap f (Node x l r) = Node (f x) (fmap f l) (fmap f r)

instance Foldable MyTree where
    foldr f z (Leaf x) = f x z
    foldr f z (Node x l r) = FO.foldr f (f x (FO.foldr f z r)) l

instance Applicative MyTree where
    pure = Leaf

    Leaf f <*> t = fmap f t
    Node f lf rf <*> Leaf x = Node (f x) (lf <*> Leaf x) (rf <*> Leaf x)
    Node f lf rf <*> Node x l r = Node (f x) (lf <*> l) (rf <*> r)

{-
Примеры вызовов из ghci

Пусть:
t1 = Node 10 (Leaf 5) (Node 20 (Leaf 15) (Leaf 25))
t2 = Node 3 (Leaf 4) (Node 5 (Leaf 6) (Leaf 7))
t3 = Node [1] (Leaf [2]) (Leaf [3])

Foldable
FO.fold t3
-- [2,1,3]

foldMap M.Sum t1
-- Sum {getSum = 75}

FO.foldr (+) 0 t1
-- 75


Functor
fmap (+1) t1
-- Node 11 (Leaf 6) (Node 21 (Leaf 16) (Leaf 26))

2 <$ t1
-- Node 2 (Leaf 2) (Node 2 (Leaf 2) (Leaf 2))


Applicative
pure 42 :: MyTree Int
-- Leaf 42

pure (+1) <*> t1
-- Node 11 (Leaf 6) (Node 21 (Leaf 16) (Leaf 26))

pure (+) <*> t1 <*> t2
-- Node 13 (Leaf 9) (Node 25 (Leaf 21) (Leaf 32))

A.liftA2 (*) t1 t2
-- Node 30 (Leaf 20) (Node 100 (Leaf 90) (Leaf 175))

t1 *> t2
-- Node 3 (Leaf 4) (Node 5 (Leaf 6) (Leaf 7))

t1 <* t2
-- Node 10 (Leaf 5) (Node 20 (Leaf 15) (Leaf 25))
-}