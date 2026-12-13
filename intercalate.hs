data Tree a = E | Leaf a | Node (Tree a) (Tree a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

intercalate :: Tree a -> Tree (Tree a) -> Tree a
intercalate _ E = E
intercalate _ (Leaf xs) = xs
intercalate s (Node izq der) =
  let (izq', der') = intercalate s izq ||| intercalate s der
   in unir (unir izq' s) der'

unir :: Tree a -> Tree a -> Tree a
unir E t = t
unir t E = t
unir t1 t2 = Node t1 t2