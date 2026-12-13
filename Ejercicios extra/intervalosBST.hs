data BST a = E | N Int (BST a) a (BST a) deriving (Show)

size :: BST a -> Int
size E = 0
size (N n _ _ _) = n

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

-- Inciso a
menores :: (Ord a) => a -> BST a -> Int
menores x E = 0
menores x (N _ izq r der)
  | x < r = menores x izq
  | x == r = size izq
  | otherwise = size izq + 1 + menores x der

-- Inciso b
kEsimo :: Int -> BST a -> a
kEsimo _ E = error "Índice fuera de rango"
kEsimo k (N t izq r der)
  | k < size izq = kEsimo k izq
  | k == size izq = r
  | otherwise = kEsimo (k - 1 - size izq) der

-- Inciso c
cuantosEntre :: (Ord a) => a -> a -> BST a -> Int
cuantosEntre _ _ E = 0
cuantosEntre lo hi t1@(N t _ _ _) =
  let (menores_lo, mayores_hi) = menores lo t1 ||| mayores hi t1
   in t - menores_lo - mayores_hi

mayores :: (Ord a) => a -> BST a -> Int
mayores x E = 0
mayores x (N _ izq r der)
  | x > r = mayores x der
  | x == r = size der
  | otherwise = size der + 1 + mayores x izq