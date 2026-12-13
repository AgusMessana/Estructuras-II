data Tree a = E | N Int (Tree a) a (Tree a) deriving (Show)

-- Funciones auxiliares para los ejercicios
size :: Tree a -> Int
size E = 0
size (N t _ _ _) = t

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

toList :: Tree a -> [a]
toList E = []
toList (N _ l x r) = toList l ++ [x] ++ toList r

t2 :: Tree Int
t2 = N 6 (N 2 (N 1 E 1 E) 3 E) 5 (N 3 (N 1 E 4 E) 7 (N 1 E 8 E))

dropWhileT :: (a -> Bool) -> Tree a -> Tree a
dropWhileT _ E = E
dropWhileT f (N t izq x der)
  | size izq' /= 0 = N (size izq' + 1 + size der) izq' x der
  | f x = der'
  | otherwise = N (1 + size der) E x der
  where
    (izq', der') = dropWhileT f izq ||| dropWhileT f der