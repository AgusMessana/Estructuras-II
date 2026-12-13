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

-- Inciso a
nth :: BTree a -> Int -> a
nth Empty _ = error "Los Empty no tienen valores."
nth (Node t izq x der) n
  | n < size izq = nth izq n
  | n == size izq = x
  | otherwise = nth der (n - size izq - 1)

{-
Suponiendo que los comparadores y la función size tienen costo constante, tenemos que:
W(h) = W(h - 1) + c1 ∈ O(h)
S(h) = S(h - 1) + c2 ∈ O(h)
-}

-- Inciso b
cons :: a -> BTree a -> BTree a
cons x Empty = Node 1 Empty x Empty
cons x (Node t izq y der) = Node (t + 1) Empty x (Node t izq y der)

{-
Suponiendo que los constructores tienen costo constante, tenemos que:
W(h) ∈ O(1)
S(h) ∈ O(1)
-}

-- Inciso c
mapT :: (a -> b) -> BTree a -> BTree b
mapT _ Empty = Empty
mapT f (Node t izq x der) =
  let (izq', der') = mapT f izq ||| mapT f der
   in Node t izq' (f x) der'

{-
Suponiendo que los constructores y la función f tienen costo constante, tenemos que:
W(h) = 2W(h - 1) + c1 ∈ O(2^h)
S(h) = S(h - 1) + c2 ∈ O(h)
-}

-- Inciso d
takeT :: Int -> BTree a -> BTree a
takeT _ Empty = Empty
takeT 0 t = Empty
takeT n (Node t izq x der)
  | n < size izq = takeT n izq
  | n == size izq = izq
  | otherwise =
      let der' = takeT (n - size izq - 1) der
       in Node (size izq + 1 + size der') izq x der'

{-
Suponiendo que los comparadores y los constructores tienen costo constante, tenemos que:
W(h) = W(h - 1) + c1 ∈ O(h)
S(h) = S(h - 1) + c2 ∈ O(h)
-}

-- Inciso e
dropT :: Int -> BTree a -> BTree a
dropT _ Empty = Empty
dropT 0 t = t
dropT n (Node t izq x der)
  | n < size izq =
      let izq' = dropT n izq
       in Node (size izq' + 1 + size der) izq' x der
  | n == size izq = Node (1 + size der) Empty x der
  | otherwise = dropT (n - size izq - 1) der

{-
Suponiendo que los comparadores y constructores son de costo constantes, tenemos que:
W(h) = W(h - 1) + c1 ∈ O(h)
S(h) = S(h - 1) + c2 ∈ O(h)
-}

-- Inciso f
tabulateT :: (Int -> a) -> Int -> BTree a
tabulateT f n = tabulateTAux f 0 n

tabulateTAux :: (Int -> a) -> Int -> Int -> BTree a
tabulateTAux _ _ 0 = Empty
tabulateTAux f ini n =
  let m = n `div` 2
      (izq', der') = tabulateTAux f ini m ||| tabulateTAux f (ini + m + 1) (n - m - 1)
   in Node n izq' (f (ini + m)) der'

{-
Suponiendo que los comparadores, los constructores y la función f tienen costo constante, tenemos que:
W(n) = 2W(h/2) + c1 ∈ O(n)
S(n) = S(h/2) + c2 ∈ O(lg n)
-}