func1 :: Maybe [a -> b] -> Maybe [a] -> Maybe [b]
func1 _ Nothing  = Nothing
func1 Nothing _ = Nothing
func1 (Just []) _ = Just []
func1 _ (Just []) = Just []
func1 (Just (xs))  (Just (ys)) = Just (go xs ys)
         where
            go _ [] = []
            go [] _ = []
            go (r:rs) (t:ts) = r t : go rs ts


{-
func2 :: Maybe(a -> a) -> Maybe (b -> b) -> [(a, b)] -> [(a, b)]
func2 _ _ [] = []
func2 Nothing _ xs = {-[(Nothing, _)]-} []
func2 _ Nothing xs = {-[(_, Nothing)]-} []
--func2 (Just a) _ _ = [((Jast a), _)]
--func2 _ (Just b) _ = [(_, (Just b))]
func2 (Just f1) (Just f2) (x:xs) = (f1 (fst x) , f2 (snd x)) : func2 (Just f1) (Just f2) xs
-}

func3 :: Either String (a->b) -> Either String a -> Either String b
func3 (Left a) _ = Left a
func3 _ (Left a) = Left a
func3 (Right f) (Right a) = Right(f a) 


func4 :: Maybe (a -> b -> c) -> Maybe [a] -> Maybe [b] -> Maybe [c]
func4 Nothing _ _ = Nothing
func4 _ Nothing _ = Nothing
func4 _ _ Nothing = Nothing
func4 (Just f) (Just (x)) (Just (y)) = Just(go f x y) where
      go _ _ [] = []
      go _ [] _ = []
      go f (x:xs) (y:ys) = f x y : go f xs ys


func5 :: Maybe (a -> b) -> Maybe [Maybe a] -> Maybe [Maybe b]
func5 Nothing _ = Nothing
func5 _ Nothing = Nothing
func5 (Just a) (Just []) = Just []
func5 (Just f) (Just xs) = Just(go f xs) where
      go _ [] = []
      go f (Nothing:xs) =  Nothing : go f xs
      go f ((Just x):xs) = Just (f x) : go f xs


func6 :: (a -> b) -> (c -> d) -> [Either a c] -> [Either b d]
func6 _ _ [] = []
func6 f1 f2 xs = go f1 f2 xs where
      go f1 f2 ((Left x):xs) = Left (f1 x) : go f1 f2 xs
      go f1 f2 ((Right x):xs) = Right (f2 x) : go f1 f2 xs



func7 :: Either String (a -> b) -> Maybe a -> a -> Either String b
func7 (Left a) _ _ = (Left a)
func7 (Right f) Nothing a = Right (f a)
func7 (Right f) (Just x) _ = Right (f x)


func8 :: Maybe (a -> b) -> Maybe [Maybe a] -> Maybe [Maybe b]
func8 Nothing _ = Nothing
func8 _ Nothing = Nothing
func8 (Just f) (Just xs) = Just(go f xs) where
      go _ [] = []
      go f ((Just x):xs) = Just(f x) : go f xs
      go f (Nothing : xs) = Nothing : go f xs


func9 :: Maybe (a -> a) -> Maybe (b -> b) -> [Either a b] -> [Either a b]
func9 Nothing (Just f2) xs = go f2 xs where
      go _ [] = []
      go f2 ((Right x):xs) = Right(f2 x) : go f2 xs
func9 (Just f1) Nothing xs = go f1 xs where
      go _ [] = []
      go f1 ((Left x):xs) = Left(f1 x) : go f1 xs


--func10 :: Maybe (Either String (a -> b)) -> Maybe [Maybe a] -> Maybe (Either String [Maybe b])


func11 :: Either String (a -> b -> c) -> Either String [(a,b)] -> Either String [c] 
func11 (Left f) _ = (Left f)
func11 _ (Left a) = (Left a)
func11 _ (Right[]) = (Right[])
func11 (Right f) (Right (xs)) = Right (go f xs) where
      go _ [] = []
      go f ((a,b):xs) = f a b : go f xs

func12 :: Maybe (a -> b -> c) -> Maybe [(a, b)] -> [Maybe c]
func12 _ Nothing = [Nothing]
func12 _ (Just []) = []
func12 Nothing (Just((a, b):xs)) = Nothing : func12 Nothing (Just(xs))
func12 (Just f) (Just((a, b):xs)) =  (Just (f a b)) : func12 (Just f) (Just xs)



func13 :: Maybe(a -> a) -> Maybe (b -> b) -> [(a, b)] -> [(a, b)]
func13 _ _ [] = []
func13 Nothing Nothing _ = []
func13 (Just f1) (Just f2) (x:xs) = (f1 (fst x), f2 (snd x)) : func13 (Just f1) (Just f2) xs


{-
func14 :: Maybe (a -> b, c -> d) -> [a] -> [c] -> Maybe ([b], [d])
func14 Nothing _ _ = Nothing
func14 _ [] [] = Just([], [])
func14 (Just(f1, f2)) xs ys = (Just(go f1 f2 xs ys)) where
      go _ _ _ [] = ([], [])
      go _ _ [] _ = ([], [])
      go f1 f2 (x:xs) (y:ys) = ((f1 x), (f2 y)) : go f1 f2 xs ys
-}