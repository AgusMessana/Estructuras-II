data BST a = E | N (BST a) a (BST a) deriving (Show)

insertB :: (Ord a) => a -> BST a -> BST a
insertB x E = N E x E
insertB x t@(N l y r)
  | x < y = N (insertB x l) y r
  | x > y = N l y (insertB x r)
  | otherwise = t

fromList :: (Ord a) => [a] -> BST a
fromList = foldl (flip insertB) E

inorder :: BST a -> [a]
inorder E = []
inorder (N l x r) = inorder l ++ [x] ++ inorder r

esBST :: (Ord a) => BST a -> Bool
esBST t = let xs = inorder t in and (zipWith (<) xs (tail xs))

t :: BST Int
t = fromList [8, 3, 10, 1, 6, 14, 4, 7, 13]

desde :: (Ord a) => a -> BST a -> BST a
desde _ E = E
desde x (N izq y der)
  | x <= y = N (desde x izq) y der
  | otherwise = desde x der

hasta :: (Ord a) => a -> BST a -> BST a
hasta _ E = E
hasta x (N izq y der)
  | x >= y = N izq y (hasta x der)
  | otherwise = hasta x izq

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

rango :: (Ord a) => a -> a -> BST a -> BST a
rango _ _ E = E
rango lo hi (N izq y der)
  | y < lo = rango lo hi der
  | y > hi = rango lo hi izq
  | otherwise =
      let (mayores_lo, menores_hi) = desde lo izq ||| hasta hi der
       in N mayores_lo y menores_hi

{-
Suponiendo que los comparadores y constructores tienen costo constante, tenemos que:
W_desde(0) = c0
W_desde(h) = W_desde(h - 1) + c1 ∈ O(h)
S_desde(0) = c0
S_desde(h) = S_desde(h - 1) + c1 ∈ O(h)

W_hasta(0) = c0
W_hasta(h) = W_hasta(h - 1) + c1 ∈ O(h)
S_hasta(0) = c0
S_hasta(h) = S_hasta(h - 1) + c1 ∈ O(h)

W_rango(0) = c0
W_rango(h) = max(W_rango(h - 1), W_desde(h - 1) + W_hasta(h - 1)) + c1

S_rango(0) = c0
S_rango(h) = max(S_rango(h - 1), max(S_desde(h - 1), S_hasta(h - 1))) + c1
-}