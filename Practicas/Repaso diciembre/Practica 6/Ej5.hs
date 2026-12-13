data BTree a = Empty | Node Int (BTree a) a (BTree a) deriving (Show)

-- Funciones auxiliares para los ejercicios
size :: BTree a -> Int
size Empty = 0
size (Node t _ _ _) = t

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

toList :: BTree a -> [a]
toList Empty = []
toList (Node _ l x r) = toList l ++ [x] ++ toList r

t :: BTree Int
t =
  Node
    5
    (Node 2 (Node 1 Empty 10 Empty) 20 Empty)
    30
    (Node 2 (Node 1 Empty 40 Empty) 50 Empty)

splitAtT :: BTree a -> Int -> (BTree a, BTree a)
splitAtT Empty _ = (Empty, Empty)
splitAtT t 0 = (Empty, t)
splitAtT (Node t izq x der) n
  | n < size izq =
      let (izq', izq'') = splitAtT izq n
       in (izq', Node (size izq'' + 1 + size der) izq'' x der)
  | n == size izq = (izq, Node (1 + size der) Empty x der)
  | otherwise =
      let (der', der'') = splitAtT der (n - size izq - 1)
       in (Node (size izq + 1 + size der') izq x der', der'')

{-
W(d) = W(d - 1) + c1 ∈ O(d)
S(d) = S(d - 1) + c1 ∈ O(d)
-}