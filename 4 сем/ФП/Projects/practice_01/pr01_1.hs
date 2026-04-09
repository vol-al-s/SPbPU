-------------------------------------
-- Практические задание 1. Часть 1 --
-------------------------------------

module Pr01_1 where

{-

Напишите реализацию функций myFST, mySND, myTHRD для кортежа (a,b,c)-}
myFST :: (a, b, c) -> a
myFST (a, b, c) = a

mySND :: (a, b, c) -> b
mySND (a, b, c) = b

myTHRD :: (a, b, c) -> c
myTHRD (a, b, c) = c

--Напишите реализацию стандартных функции для работы со списками:
-- myHead - определение (через сопоставление с образцом) функции отделения головы списка
myHead :: [a] -> a
myHead (a:b) = a

-- myTail - функция отделения хвоста списка
myTail :: [a] -> [a]
myTail (a:b) = b

-- myTake - взять первые n элементов списка
myTake :: [a] -> Int -> [a]
myTake (a:b) n | n == 0       = []
               | n >= 1       = a : myTake b (n - 1)

-- myDrop - отбросить первые n элементов списка
myDrop :: [a] -> Int -> [a]
myDrop (a:b) n | n == 0       = (a:b)
               | n >= 1       = myDrop b (n - 1)


-- myProduct - перемножить все элементы списка
myProduct :: Num a => [a] -> a
myProduct [] = 1
myProduct (a:b) = a * myProduct(b) 

-- myZip - попарное объединение двух списков в список пар, длина итогового списка по длине самого короткого из входных списков
myZip :: [a] -> [b] -> [(a, b)]
myZip [] _ = []
myZip _ [] = []
myZip (a:b) (x:y) = (a, x) : myZip b y

-- myZip3 объединение трех списков в список троек
myZip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
myZip3 [] _ _ = []
myZip3 _ [] _ = []
myZip3 _ _ [] = []
myZip3 (a:b) (x:y) (n:m) = (a, x, n) : myZip3 b y m

-- myUnzip - разделение списка пар на пару списков
myUnzip :: [(a, b)] -> ([a], [b])
myUnzip [] = ([], [])
myUnzip ((x, y) : xys) = (x : xs, y : ys)
  where
    (xs, ys) = myUnzip xys

--Напишите реализацию стандартных функции высшего порядка для работы со списками:
-- myFilter - применение предиката к каждому элементу списка (две реализации: с использованием охранных выражений и if-then-else)
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter pred (a:b) | pred a        = a : myFilter pred b
                    | otherwise     = myFilter pred b

myFilter2 :: (a -> Bool) -> [a] -> [a]
myFilter2 _ [] = []
myFilter2 pred (a:b) = if pred a then a : myFilter2 pred b else myFilter2 pred b

-- myMap - применение функции одного аргумента к каждому элементу списка
myMap :: (a -> b) -> [a] -> [b]
myMap _ [] = []
myMap f (a:b) = f a : myMap f b

-- myZipWith - применение функции двух аргументов к двум спискам
myZipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
myZipWith _ [] _ = []
myZipWith _ _ [] = []
myZipWith f (a:b) (x:y) = f a x : myZipWith f b y

-- myZipWith3 - применение функции трех аргументов к трем спискам
myZipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
myZipWith3 _ [] _ _ = []
myZipWith3 _ _ [] _ = []
myZipWith3 _ _ _ [] = []
myZipWith3 f (a:b) (x:y) (n:m) = f a x n : myZipWith3 f b y m

-- myAll - проверяет удовлетворяют ли все элементы списка предикату
myAll :: (a -> Bool) -> [a] -> Bool
myAll _ [] = True
myAll pred (a:b) | pred a      = myAll pred b
                 | otherwise   = False

-- myAny - проверяет удовлетворяют ли хотя бы один элемент списка предикату
myAny :: (a -> Bool) -> [a] -> Bool
myAny _ [] = False
myAny pred (a:b) | pred a       = True
                 | otherwise    = myAny pred b

-- myComposition - композиция двух функций (.)
myComposition :: (f -> a) -> (f2 -> f) -> f2 -> a
myComposition f f2 x = f (f2 x)