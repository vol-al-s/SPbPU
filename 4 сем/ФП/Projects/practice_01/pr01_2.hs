-------------------------------------
-- Практические задание 1. Часть 2 --
-------------------------------------

module Pr01_2 where



--Напишите реализацию функций:
-- myZipSave - попарное объединение двух списков в список пар и сохранение хвоста более длинного списка 
myZipSave :: [a] -> [b] -> ([(a, b)], Either [a] [b])
myZipSave [] a = ([], Right a)
myZipSave a [] = ([], Left a)
myZipSave (x:xs) (y:ys) = ((x, y) : fst (myZipSave xs ys), snd (myZipSave xs ys))

-- myUnzipSave - разделение списка пар на пару списков с восстановлением более длинного списка если исходные списки были разного размера
myUnzipSave :: ([(a, b)], Either [a] [b]) -> ([a],[b])
myUnzipSave ([], Right a) = ([], a)
myUnzipSave ([], Left a) = (a, [])
myUnzipSave (((x,y): xs), z) = ((x : fst (myUnzipSave (xs, z))), (y : snd (myUnzipSave (xs, z)))) 

-- myReverse - разворот списка с использованием сверток
myReverse :: [a] -> [a]
myReverse = foldl (\x y -> y : x) []

-- myFoldl1 - левая свертка для не пустых списков (без инициирующего значения)
myFoldl1 :: (a -> a -> a) -> [a] -> a
myFoldl1 f [] = error "empty list"
myFoldl1 f [xs] = xs
myFoldl1 f (x:xs) = myFoldl1 f (x `f` (head xs) : (tail xs)) 

-- myFoldr1 - правая свертка для не пустых списков (без инициирующего  значения)
myFoldr1 :: (a -> a -> a) -> [a] -> a
myFoldr1 f [] = error "empty list"
myFoldr1 f [xs] = xs
myFoldr1 f (x:xs) = x `f` myFoldr1 f xs

-- myTakeWhile - реализовать с использованием сверток
myTakeWhile :: (a -> Bool) -> [a] -> [a]
myTakeWhile pred [] = []
myTakeWhile pred (x:xs) = foldr (\x y -> if pred x then x : y else y) [] (x:xs)

-- mySpan - реализовать с использованием сверток
mySpan :: (a -> Bool) -> [a] -> ([a], [a])
mySpan pred = foldr (\x (ys, zs) -> if pred x then (x:ys, zs) else ([], x:zs)) ([], [])

-- myMaybe - обработка возможно отсутствующего значения или возвращение значение по умолчанию (maybe)
myMaybe :: (a -> b) -> b -> Maybe a -> b
myMaybe _ x Nothing = x
myMaybe f _ (Just x) = f x

-- myMap - реализуйте функцию map с использованием типа MyList из материалов лекции
data MyList a = MyEmpty | MyCons a (MyList a) 
myMap :: (a -> b) -> MyList a -> MyList b
myMap _ MyEmpty = MyEmpty
myMap f (MyCons x xs) = MyCons (f x) (myMap f xs)

-- myUnFoldr - развертка (опеpрация обратная к свертке)
fNo :: Maybe (a,b) -> Bool
fNo Nothing = True
fNo _ = False

myUnFoldr :: (b -> Maybe (a,b)) -> b -> [a]
myUnFoldr f a | fNo (f a) == True = []
              | otherwise = x : myUnFoldr f a1 
                    where Just (x, a1) = f a

-- Расширьте типы для выпекания тортов из материалов лекции:
    -- Добавить возможность испечь не менее трех типов тортов
    -- Контроль числа и объема используемых ингредиентов
    -- Обработку недостатка или отсутствия ингредиентов

{-
data Ingredients = Oil | Chocolate | Egg | Flour | Shugar | BakingPowder 
                 | Peanut
                 | Caramel
                 | Milk
                 | CondensedMilk
                 | Kefir
                 | Jam 
                 deriving (Show, Eq)

data FillingMix = OilChocolateMix deriving Show
data Dough = CakeDough deriving Show
data CakeDough = ChocolateCakeDough deriving Show
data Cake = ChocolateCake deriving Show
data Action = Bake | FryAndAssemble deriving Show

data SnickersFilling = PeanutCaramelMix deriving Show
data SnickersDough = SnickersChocolateDough deriving Show
data SnickersCakeFinal = ReadySnickersCake deriving Show

data CrepeBatter = LiquidCrepeBatter deriving Show
data CrepeCream = CondensedMilkCream deriving Show
data CrepeCakeFinal = ReadyCrepeCake deriving Show

data KefirBatter = LiquidKefirBatter deriving Show
data StumpDough = JamKefirDough deriving Show
data StumpCakeFinal = ReadyStumpCake deriving Show

hasEnough :: Ingredients -> Int -> [(Ingredients, Int)] -> Bool
hasEnough _ _ [] = False
hasEnough ing amount ((x, count):xs)
    | x == ing && count >= amount = True
    | otherwise = hasEnough ing amount xs

makeCakeMix :: [(Ingredients, Int)] -> Either String FillingMix
makeCakeMix ingredients
    | not (hasEnough Oil 200 ingredients) = Left "Не хватает масла"
    | not (hasEnough Chocolate 100 ingredients) = Left "Не хватает шоколада" 
    | otherwise = Right OilChocolateMix

cakeDough :: [(Ingredients, Int)] -> Either String Dough
cakeDough ingredients
    | not (hasEnough Egg 8 ingredients) = Left "Не хватает яиц"
    | not (hasEnough Flour 150 ingredients) = Left "Не хватает муки"
    | not (hasEnough Shugar 200 ingredients) = Left "Не хватает сахара"
    | not (hasEnough BakingPowder 10 ingredients) = Left "Не хватает разрыхлителя"
    | otherwise = Right CakeDough

chocolateCakeDough :: Dough -> FillingMix -> Either String CakeDough
chocolateCakeDough CakeDough OilChocolateMix = Right ChocolateCakeDough

chocolateCake :: CakeDough -> Action -> Cake
chocolateCake ChocolateCakeDough Bake = ChocolateCake
chocolateCake _ _ = error "торт нужно печь (Bake)!"

-- сникерс
makeSnickersFilling :: [(Ingredients, Int)] -> Either String SnickersFilling
makeSnickersFilling ingredients
    | not (hasEnough Peanut 150 ingredients) = Left "Не хватает арахиса"
    | not (hasEnough Caramel 200 ingredients) = Left "Не хватает карамели"
    | otherwise = Right PeanutCaramelMix

snickersDoughMake :: Dough -> SnickersFilling -> Either String SnickersDough
snickersDoughMake CakeDough PeanutCaramelMix = Right SnickersChocolateDough

snickersCake :: SnickersDough -> Action -> SnickersCakeFinal
snickersCake SnickersChocolateDough Bake = ReadySnickersCake
snickersCake _ _ = error "Сникерс нужно печь!"

-- блинный торт
makeCrepeBatter :: [(Ingredients, Int)] -> Either String CrepeBatter
makeCrepeBatter ingredients
    | not (hasEnough Milk 500 ingredients) = Left "Не хватает молока"
    | not (hasEnough Egg 3 ingredients) = Left "Не хватает яиц"
    | not (hasEnough Flour 200 ingredients) = Left "Не хватает муки"
    | otherwise = Right LiquidCrepeBatter

makeCrepeCream :: [(Ingredients, Int)] -> Either String CrepeCream
makeCrepeCream ingredients
    | not (hasEnough CondensedMilk 300 ingredients) = Left "Не хватает сгущенки"
    | otherwise = Right CondensedMilkCream

crepeCake :: CrepeBatter -> CrepeCream -> Action -> Either String CrepeCakeFinal
crepeCake LiquidCrepeBatter CondensedMilkCream FryAndAssemble = Right ReadyCrepeCake
crepeCake _ _ _ = Left "Блины нужно жарить и собирать!"

-- трухлявый пень
makeKefirBatter :: [(Ingredients, Int)] -> Either String KefirBatter
makeKefirBatter ingredients
    | not (hasEnough Kefir 200 ingredients) = Left "Не хватает кефира"
    | not (hasEnough Flour 200 ingredients) = Left "Не хватает муки"
    | not (hasEnough BakingPowder 10 ingredients) = Left "Не хватает разрыхлителя"
    | otherwise = Right LiquidKefirBatter

makeStumpDough :: KefirBatter -> [(Ingredients, Int)] -> Either String StumpDough
makeStumpDough LiquidKefirBatter ingredients
    | not (hasEnough Jam 200 ingredients) = Left "Не хватает варенья"
    | otherwise = Right JamKefirDough

stumpCake :: StumpDough -> Action -> StumpCakeFinal
stumpCake JamKefirDough Bake = ReadyStumpCake
stumpCake _ _ = error "Трухлявый пень нужно печь!"
-}



data Ingredients = Oil | Chocolate | Egg | Flour | Shugar | BakingPowder 
                 | Peanut
                 | Caramel
                 | Milk
                 | CondensedMilk
                 | Kefir
                 | Jam 
                 deriving (Show, Eq)

data ChocolateCakeType
data SnickersCakeType
data CrepeCakeType
data StumpCakeType

data FillingMix a = OilChocolateMix | PeanutCaramelMix deriving Show
data Dough a = CakeDough deriving Show
data CakeDough a = ChocolateCakeDough | SnickersChocolateDough | JamKefirDough deriving Show
data Cake a = ChocolateCake | ReadySnickersCake | ReadyCrepeCake | ReadyStumpCake deriving Show
data Action = Bake | FryAndAssemble deriving Show

data CrepeBatter a = LiquidCrepeBatter deriving Show
data CrepeCream a = CondensedMilkCream deriving Show
data KefirBatter a = LiquidKefirBatter deriving Show

hasEnough :: Ingredients -> Int -> [(Ingredients, Int)] -> Bool
hasEnough _ _ [] = False
hasEnough ing amount ((x, count):xs)
    | x == ing && count >= amount = True
    | otherwise = hasEnough ing amount xs

makeCakeMix :: [(Ingredients, Int)] -> Either String (FillingMix ChocolateCakeType)
makeCakeMix ingredients
    | not (hasEnough Oil 200 ingredients) = Left "Не хватает масла"
    | not (hasEnough Chocolate 100 ingredients) = Left "Не хватает шоколада" 
    | otherwise = Right OilChocolateMix

cakeDough :: [(Ingredients, Int)] -> Either String (Dough ChocolateCakeType)
cakeDough ingredients
    | not (hasEnough Egg 8 ingredients) = Left "Не хватает яиц"
    | not (hasEnough Flour 150 ingredients) = Left "Не хватает муки"
    | not (hasEnough Shugar 200 ingredients) = Left "Не хватает сахара"
    | not (hasEnough BakingPowder 10 ingredients) = Left "Не хватает разрыхлителя"
    | otherwise = Right CakeDough

chocolateCakeDough :: Dough ChocolateCakeType -> FillingMix ChocolateCakeType -> Either String (CakeDough ChocolateCakeType)
chocolateCakeDough CakeDough OilChocolateMix = Right ChocolateCakeDough

chocolateCake :: CakeDough ChocolateCakeType -> Action -> Cake ChocolateCakeType
chocolateCake ChocolateCakeDough Bake = ChocolateCake
chocolateCake _ _ = error "торт нужно печь (Bake)!"

-- сникерс
makeSnickersFilling :: [(Ingredients, Int)] -> Either String (FillingMix SnickersCakeType)
makeSnickersFilling ingredients
    | not (hasEnough Peanut 150 ingredients) = Left "Не хватает арахиса"
    | not (hasEnough Caramel 200 ingredients) = Left "Не хватает карамели"
    | otherwise = Right PeanutCaramelMix

snickersDoughMake :: Dough SnickersCakeType -> FillingMix SnickersCakeType -> Either String (CakeDough SnickersCakeType)
snickersDoughMake CakeDough PeanutCaramelMix = Right SnickersChocolateDough

snickersCake :: CakeDough SnickersCakeType -> Action -> Cake SnickersCakeType
snickersCake SnickersChocolateDough Bake = ReadySnickersCake
snickersCake _ _ = error "Сникерс нужно печь!"

-- блинный торт
makeCrepeBatter :: [(Ingredients, Int)] -> Either String (CrepeBatter CrepeCakeType)
makeCrepeBatter ingredients
    | not (hasEnough Milk 500 ingredients) = Left "Не хватает молока"
    | not (hasEnough Egg 3 ingredients) = Left "Не хватает яиц"
    | not (hasEnough Flour 200 ingredients) = Left "Не хватает муки"
    | otherwise = Right LiquidCrepeBatter

makeCrepeCream :: [(Ingredients, Int)] -> Either String (CrepeCream CrepeCakeType)
makeCrepeCream ingredients
    | not (hasEnough CondensedMilk 300 ingredients) = Left "Не хватает сгущенки"
    | otherwise = Right CondensedMilkCream

crepeCake :: CrepeBatter CrepeCakeType -> CrepeCream CrepeCakeType -> Action -> Either String (Cake CrepeCakeType)
crepeCake LiquidCrepeBatter CondensedMilkCream FryAndAssemble = Right ReadyCrepeCake
crepeCake _ _ _ = Left "Блины нужно жарить и собирать!"

-- трухлявый пень
makeKefirBatter :: [(Ingredients, Int)] -> Either String (KefirBatter StumpCakeType)
makeKefirBatter ingredients
    | not (hasEnough Kefir 200 ingredients) = Left "Не хватает кефира"
    | not (hasEnough Flour 200 ingredients) = Left "Не хватает муки"
    | not (hasEnough BakingPowder 10 ingredients) = Left "Не хватает разрыхлителя"
    | otherwise = Right LiquidKefirBatter

makeStumpDough :: KefirBatter StumpCakeType -> [(Ingredients, Int)] -> Either String (CakeDough StumpCakeType)
makeStumpDough LiquidKefirBatter ingredients
    | not (hasEnough Jam 200 ingredients) = Left "Не хватает варенья"
    | otherwise = Right JamKefirDough

stumpCake :: CakeDough StumpCakeType -> Action -> Cake StumpCakeType
stumpCake JamKefirDough Bake = ReadyStumpCake
stumpCake _ _ = error "Трухлявый пень нужно печь!"




--ДОПОЛНЕНИЕ
{-
В процессе работы использовалась нейросеть Perplexity.

Данная нейросеть использовалась для более детального разбора материалов,
закрытия пробелов в теории, необходимой для решения заданий,
а также для консультации в ходе решения, когда заходил в тупик.
Некоторые Примеры использования нейросети:

1)расскажи подробнее про свертки.
В какой ситуации какие свертки больше подходят, приведи еще примеры их использования.

2)расскажи подробнее про типы, как именно они работают, как как задаются.
На примере с пирогом из лекции расскажи как работать с типами в консоли
и как получать и выводить нужный результат ?

3)я дам тебе материал лекции,
тебе нужно максимально подробно объяснить мне всю теорию из этой лекции,
привести примеры и поясняющие комментарии для каждой подтемы
-}



foo :: Maybe (a -> a) -> Either String [a] -> Either String [a]
foo Nothing (Right a) = (Right a)
foo Nothing (Left a) = (Left a)
foo _ (Left a) = (Left a)
foo (Just f) (Right(xs)) = Right(go f xs) where
    go _ [] = []
    go f (x:xs) = (f x) : go f xs


foo1 :: Maybe (a -> a) -> Maybe (Maybe [a]) -> Maybe (Maybe [a])
foo1 Nothing Nothing = Nothing
foo1 Nothing (Just Nothing) = Just Nothing
foo1 Nothing (Just (Just xs)) = Just (Just xs)
foo1 (Just _) Nothing = Nothing
foo1 (Just _) (Just Nothing) = Just Nothing
foo1 (Just f) (Just (Just xs)) = Just (Just (go f xs))
  where
    go _ [] = []
    go g (x:xt) = g x : go g xt

