data Tree a = E | L a | N Int (Tree a) (Tree a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

size :: Tree a -> Int
size E = 0
size (L _) = 1
size (N n _ _) = n

-- Inciso a
insertAt :: Int -> a -> Tree a -> Tree a
insertAt _ x E = L x
insertAt 0 x t = N (size t + 1) (L x) t
insertAt pos x (L y) = N 2 (L y) (L x)
insertAt pos x (N t izq der)
  | pos < size izq = N (t + 1) (insertAt pos x izq) der
  | pos == size izq = unir izq (unir (L x) der)
  | otherwise = N (t + 1) izq (insertAt (pos - size izq) x der)

unir :: Tree a -> Tree a -> Tree a
unir E t = t
unir t E = t
unir t1 t2 = N (size t1 + size t2) t1 t2

-- Inciso b
indices :: (a -> Bool) -> Tree a -> Tree Int
indices p t = indicesAux p t 0

indicesAux :: (a -> Bool) -> Tree a -> Int -> Tree Int
indicesAux _ E _ = E
indicesAux p (L x) ind = if p x then L ind else E
indicesAux p (N t izq der) ind =
  let (izq', der') = indicesAux p izq ind ||| indicesAux p der (ind + size izq)
   in unir izq' der'