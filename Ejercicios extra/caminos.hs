data Tree a = E | N (Tree a) a (Tree a)

t :: Tree Int
t = N (N (N E 1 E) 3 (N E 4 E)) 5 (N E 8 (N E 9 E))

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

caminos :: Tree a -> [[a]]
caminos E = []
caminos (N E x E) = [[x]]
caminos (N izq x der) =
  let (izq', der') = caminos izq ||| caminos der
   in map (x :) (izq' ++ der')