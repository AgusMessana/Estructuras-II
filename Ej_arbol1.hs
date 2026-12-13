data Tree a = E | N Int (Tree a) (Tree a) | L a deriving (Show)

-- arma un árbol balanceado a partir de una lista
fromList :: [a] -> Tree a
fromList [] = E
fromList [x] = L x
fromList xs =
  let (l, r) = splitAt (length xs `div` 2) xs
      tl = fromList l
      tr = fromList r
   in N (length xs) tl tr

-- recorrido inorder
toList :: Tree a -> [a]
toList E = []
toList (L x) = [x]
toList (N _ l r) = toList l ++ toList r

-- chequea que los tamaños guardados en los nodos sean correctos
tamOk :: Tree a -> Bool
tamOk E = True
tamOk (L _) = True
tamOk (N n l r) = n == length (toList l) + length (toList r) && tamOk l && tamOk r

-- ===== pruebas =====
t5 :: Tree Int
t5 = fromList [0, 1, 2, 3, 4]

prueba :: Tree Int -> Int -> ([Int], [Int], Bool)
prueba t n =
  let (a, b) = divide t n
   in (toList a, toList b, tamOk a && tamOk b)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

size :: Tree a -> Int
size E = 0
size (L _) = 1
size (N t _ _) = t

-- Inciso a
divide :: Tree a -> Int -> (Tree a, Tree a)
divide t 0 = (E, t)
divide E _ = (E, E)
divide (L x) n = (L x, E)
divide (N t izq der) n
  | n < size izq =
      let (izq_prim, izq_desp) = divide izq n
       in (izq_prim, N (size izq_desp + size der) izq_desp der)
  | n == size izq = (izq, der)
  | otherwise =
      let (der_prim, der_desp) = divide der (n - size izq)
       in (N (size izq + size der_prim) izq der_prim, der_desp)

-- Inciso b
interleave :: Tree a -> Tree a -> Tree a
interleave E t = t
interleave t E = t
interleave t1@(L x) t2@(L y) = N 2 t1 t2
interleave t1@(L x) t2@(N n izq der) = N (n + 1) t1 t2
interleave (N n1 izq1 der1) t2@(L x) =
  let (prims, desp) = divide t2 (size izq1)
      (izq', der') = interleave izq1 prims ||| interleave der1 desp
   in N (n1 + 1) izq' der'
interleave (N n1 izq1 der1) t2@(N n2 izq2 der2)
  | size izq1 == size izq2 =
      let (izq', der') = interleave izq1 izq2 ||| interleave der1 der2
       in N (n1 + n2) izq' der'
  | otherwise =
      let (prims, desp) = divide t2 (size izq1)
          (izq', der') = interleave izq1 prims ||| interleave der1 desp
       in N (n1 + n2) izq' der'

{-
Suponiendo que los comparadores, constructores, size y operaciones aritméticas tienen costo constante, tenemos que:
W(h) = 2W(h - 1) + c1
S(h) = S(h - 1) + c2
-}