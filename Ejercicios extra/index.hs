data T a = E | N Int (T a) a (T a) -- el Int es el tamaño del subárbol

size :: T a -> Int
size E = 0
size (N t _ _ _) = t

t :: T Int
t = N 6 (N 3 (N 1 E 1 E) 3 (N 1 E 4 E)) 5 (N 2 E 8 (N 1 E 9 E))

index :: Int -> T a -> Maybe a
index _ E = Nothing
index k (N _ izq x der)
  | k < size izq = index k izq
  | k == size izq = Just x
  | otherwise = index (k - size izq - 1) der