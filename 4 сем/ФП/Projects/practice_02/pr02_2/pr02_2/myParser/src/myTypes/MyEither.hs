module MyTypes.MyEither( MyEither(..)) where

import qualified Data.Foldable as FO
import qualified Data.Semigroup as S
import qualified Data.List.NonEmpty as NE
import qualified Control.Applicative as A

data MyEither e a
    = MyLeft e
    | MyRight a
    deriving (Show, Eq, Read, Ord)

instance Functor (MyEither e) where
    fmap _ (MyLeft e) = MyLeft e
    fmap f (MyRight x) = MyRight (f x)

instance Foldable (MyEither e) where
    foldr _ z (MyLeft _) = z
    foldr f z (MyRight x) = f x z

instance (Semigroup e, Semigroup a) => Semigroup (MyEither e a) where
    MyRight x <> MyRight y = MyRight (x <> y)
    MyLeft e1 <> MyLeft e2 = MyLeft (e1 <> e2)
    MyLeft e <> _ = MyLeft e
    _ <> MyLeft e = MyLeft e

instance Semigroup e => Applicative (MyEither e) where
    pure = MyRight

    MyLeft e <*> _ = MyLeft e
    MyRight f <*> mx = fmap f mx

{-
Примеры вызовов из ghci

Foldable
FO.fold (MyRight [1,2,3] :: MyEither String [Int])
-- [1,2,3]

FO.fold (MyLeft "err" :: MyEither String [Int])
-- []

foldMap (\x -> [x, x + 1]) (MyRight 5 :: MyEither String Int)
-- [5,6]

foldMap (\x -> [x, x + 1]) (MyLeft "err" :: MyEither String Int)
-- []

FO.foldr (+) 10 (MyRight 5 :: MyEither String Int)
-- 15

FO.foldr (+) 10 (MyLeft "err" :: MyEither String Int)
-- 10


Semigroup
MyRight "ab" <> MyRight "cd"
-- MyRight "abcd"

MyLeft "e1" <> MyLeft "e2"
-- MyLeft "e1e2"

MyLeft "err" <> MyRight "ok"
-- MyLeft "err"

MyRight "ok" <> MyLeft "err"
-- MyLeft "err"

S.sconcat (MyRight "ab" NE.:| [MyRight "cd", MyRight "ef"])
-- MyRight "abcdef"

S.stimes 3 (MyRight "ab")
-- MyRight "ababab"


Functor
fmap (+1) (MyRight 5 :: MyEither String Int)
-- MyRight 6

fmap (+1) (MyLeft "err" :: MyEither String Int)
-- MyLeft "err"

100 <$ (MyRight 7 :: MyEither String Int)
-- MyRight 100

100 <$ (MyLeft "err" :: MyEither String Int)
-- MyLeft "err"


Applicative
pure 42 :: MyEither String Int
-- MyRight 42

MyRight (+1) <*> (MyRight 5 :: MyEither String Int)
-- MyRight 6

MyRight (+) <*> (MyRight 2 :: MyEither String Int) <*> (MyRight 3 :: MyEither String Int)
-- MyRight 5

MyLeft "err" <*> (MyRight 5 :: MyEither String Int)
-- MyLeft "err"

A.liftA2 (*) (MyRight 4 :: MyEither String Int) (MyRight 5 :: MyEither String Int)
-- MyRight 20

(MyRight 1 :: MyEither String Int) *> (MyRight 2 :: MyEither String Int)
-- MyRight 2

(MyRight 1 :: MyEither String Int) <* (MyRight 2 :: MyEither String Int)
-- MyRight 1

(MyLeft "err" :: MyEither String Int) *> (MyRight 2 :: MyEither String Int)
-- MyLeft "err"
-}