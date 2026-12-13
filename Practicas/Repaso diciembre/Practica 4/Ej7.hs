data PHeaps a = Empty | Root a [PHeaps a] deriving (Show)

-- pairing heap válido
h1 :: PHeaps Int
h1 = Root 1 [Root 4 [Root 9 []], Root 2 [Root 5 [], Root 3 []], Root 7 []]

-- otro válido
h2 :: PHeaps Int
h2 = Root 3 [Root 6 [], Root 8 [Root 10 []]]

-- NO es heap: el 2 está debajo del 4
noHeap :: PHeaps Int
noHeap = Root 1 [Root 4 [Root 2 []], Root 5 []]

-- todos los elementos, para comparar
elems :: PHeaps a -> [a]
elems Empty = []
elems (Root x hs) = x : concat (map elems hs)

-- Inciso a
isPHeap :: (Ord a) => PHeaps a -> Bool
isPHeap Empty = True
isPHeap (Root x hijos) =
  (and (map isPHeap hijos))
    && (and (map (okHijo x) hijos))

okHijo :: (Ord a) => a -> PHeaps a -> Bool
okHijo x Empty = True
okHijo x (Root y _) = x <= y

-- Inciso b
merge :: (Ord a) => PHeaps a -> PHeaps a -> PHeaps a
merge Empty h = h
merge h Empty = h
merge h1@(Root x hijos1) h2@(Root y hijos2)
  | x <= y = Root x (h2 : hijos1)
  | otherwise = Root y (h1 : hijos2)

-- Inciso c
insert' :: (Ord a) => PHeaps a -> a -> PHeaps a
insert' h x = merge h (Root x [])

-- Inciso d
concatHeaps :: (Ord a) => [PHeaps a] -> PHeaps a
concatHeaps heaps = foldr merge Empty heaps

-- Inciso e
delMin :: (Ord a) => PHeaps a -> Maybe (a, PHeaps a)
delMin Empty = Nothing
delMin (Root x hijos) = Just (x, concatHeaps hijos)