module MyTypes.MyMaybe( MyMaybe(..)) where

import qualified Data.Foldable as FO
import qualified Data.Semigroup as S
import qualified Data.List.NonEmpty as NE
import qualified Data.Monoid as M
import qualified Control.Applicative as A

data MyMaybe a
    = MyNothing
    | MyJust a
    deriving (Show, Eq, Read, Ord)

instance Functor MyMaybe where
    fmap _ MyNothing = MyNothing
    fmap f (MyJust x) = MyJust (f x)

instance Foldable MyMaybe where
    foldr _ z MyNothing = z
    foldr f z (MyJust x) = f x z

instance Semigroup a => Semigroup (MyMaybe a) where
    MyNothing <> y = y
    x <> MyNothing = x
    MyJust x <> MyJust y = MyJust (x <> y)

instance Semigroup a => Monoid (MyMaybe a) where
    mempty = MyNothing
    mappend = (<>)

instance Applicative MyMaybe where
    pure = MyJust

    MyNothing <*> _ = MyNothing
    MyJust f <*> mx = fmap f mx

{-
Примеры вызовов из ghci

Foldable
FO.fold (MyJust [1,2,3])
-- [1,2,3]

FO.fold (MyNothing :: MyMaybe [Int])
-- []

foldMap M.Sum (MyJust 5)
-- Sum {getSum = 5}

foldMap M.Sum MyNothing
-- Sum {getSum = 0}

FO.foldr (+) 10 (MyJust 5)
-- 15

FO.foldr (+) 10 MyNothing
-- 10


Semigroup
MyJust "ab" <> MyJust "cd"
-- MyJust "abcd"

MyNothing <> MyJust "hello"
-- MyJust "hello"

MyJust "hello" <> MyNothing
-- MyJust "hello"

S.sconcat (MyJust "ab" NE.:| [MyJust "cd", MyNothing, MyJust "ef"])
-- MyJust "abcdef"

S.stimes 3 (MyJust "ab")
-- MyJust "ababab"


Monoid
M.mappend (MyJust "ab") (MyJust "cd")
-- MyJust "abcd"

M.mappend MyNothing (MyJust "xy")
-- MyJust "xy"

M.mconcat [MyJust "ab", MyNothing, MyJust "cd"]
-- MyJust "abcd"

M.mconcat [] :: MyMaybe String
-- MyNothing


Functor
fmap (+1) (MyJust 5)
-- MyJust 6

fmap (+1) MyNothing
-- MyNothing

100 <$ MyJust 7
-- MyJust 100

100 <$ MyNothing
-- MyNothing


Applicative
pure 42 :: MyMaybe Int
-- MyJust 42

MyJust (+1) <*> MyJust 5
-- MyJust 6

MyJust (+) <*> MyJust 2 <*> MyJust 3
-- MyJust 5

MyNothing <*> MyJust 5
-- MyNothing

A.liftA2 (*) (MyJust 4) (MyJust 5)
-- MyJust 20

MyJust 1 *> MyJust 2
-- MyJust 2

MyJust 1 <* MyJust 2
-- MyJust 1

MyNothing *> MyJust 2
-- MyNothing
-}