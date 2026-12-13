data BST a = Hoja | Nodo (BST a) a (BST a) deriving (Show)

toList :: BST a -> [a]
toList Hoja = []
toList (Nodo l x r) = toList l ++ [x] ++ toList r

b1 :: BST Int
b1 =
  Nodo
    ( Nodo
        (Nodo Hoja 1 Hoja)
        3
        (Nodo (Nodo Hoja 4 Hoja) 6 (Nodo Hoja 7 Hoja))
    )
    8
    ( Nodo
        Hoja
        10
        (Nodo (Nodo Hoja 13 Hoja) 14 Hoja)
    )

-- BST válido con 2, 5, 9, 12
b2 :: BST Int
b2 = Nodo (Nodo Hoja 2 Hoja) 5 (Nodo (Nodo Hoja 9 Hoja) 12 Hoja)

-- NO es BST: el 9 está a la izquierda del 8
noBST1 :: BST Int
noBST1 = Nodo (Nodo Hoja 3 (Nodo Hoja 9 Hoja)) 8 (Nodo Hoja 10 Hoja)

-- NO es BST: el 4 está a la derecha de la raíz 6
noBST2 :: BST Int
noBST2 = Nodo (Nodo Hoja 3 Hoja) 6 (Nodo (Nodo Hoja 4 Hoja) 9 Hoja)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

-- Inciso a
maximum' :: (Ord a) => BST a -> a
maximum' Hoja = error "Las Hojas no guardan valores."
maximum' (Nodo _ x Hoja) = x
maximum' (Nodo _ x der) = maximum' der

-- Inciso b
checkBST :: (Ord a) => BST a -> Bool
checkBST Hoja = True
checkBST (Nodo izq x der) =
  checkBST izq && checkBST der && okIzq izq x && okDer der x

okIzq :: (Ord a) => BST a -> a -> Bool
okIzq Hoja _ = True
okIzq t x = maximum' t <= x

okDer :: (Ord a) => BST a -> a -> Bool
okDer Hoja _ = True
okDer t x = minimum' t > x

minimum' :: (Ord a) => BST a -> a
minimum' Hoja = error "Las Hojas no guardan valores."
minimum' (Nodo Hoja x _) = x
minimum' (Nodo izq x _) = minimum' izq

-- Inciso c
splitBST :: (Ord a) => BST a -> a -> (BST a, BST a)
splitBST Hoja _ = (Hoja, Hoja)
splitBST (Nodo izq x der) y
  | x <= y =
      let (der_menor, der_mayor) = splitBST der y
       in (Nodo izq x der_menor, der_mayor)
  | otherwise =
      let (izq_menor, izq_mayor) = splitBST izq y
       in (izq_menor, Nodo izq_mayor x der)

-- Inciso d
join' :: (Ord a) => BST a -> BST a -> BST a
join' Hoja t = t
join' t Hoja = t
join' (Nodo izq x der) t2 =
  let (menores_x, mayores_x) = splitBST t2 x
      (izq_fin, der_fin) = join' izq menores_x ||| join' der mayores_x
   in Nodo izq_fin x der_fin

-- Inciso b.2
checkBST' :: Ord a => BST a -> Bool
checkBST' t = checkBSTAux Nothing Nothing t

checkBSTAux :: Ord a => Maybe a -> Maybe a -> BST a -> Bool
checkBSTAux _ _ Hoja = True
checkBSTAux piso techo (Nodo izq x der) =
  cumplePiso piso x &&
  cumpleTecho techo x &&
  is_izq && is_der
  where (is_izq, is_der) = checkBSTAux piso (Just x) izq ||| checkBSTAux (Just x) techo der

cumplePiso :: (Ord a) => Maybe a -> a -> Bool
cumplePiso Nothing _ = True
cumplePiso (Just p) x = p < x

cumpleTecho :: (Ord a) => Maybe a -> a -> Bool
cumpleTecho Nothing _ = True
cumpleTecho (Just t) x = t >= x