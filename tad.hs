-- Ejercicio 1
{-
tad OrderedSet (A : Ordered Set) where
import Maybe, Bool
  empty   : OrderedSet A                        -- construye un conjunto vacío
  insert  : A → OrderedSet A → OrderedSet A     -- agrega un elemento al conjunto ordenado
  find    : A → OrderedSet A → Bool             -- busca un elemento en un conjunto ordenado
  minimum : OrderedSet A → Maybe A              -- devuelve el menor elemento en un conjunto ordenado
  delete  : A → OrderedSet A → OrderedSet A     -- elimina un elemento del conjunto
  ceiling : A → OrderedSet A → Maybe A          -- devuelve el menor elemento del conjunto mayor o igual al elemento dado

Constructores: empty / insert

find _ empty = False
find x (insert y s) = if x == y then True else find x s

minimum empty = Nothing
minimum (insert y s) =
  case (minimum s) of
    Nothing -> Just y
    Just m -> Just (min y m)

delete _ empty = empty
delete x (insert y s) = if x == y then delete x s else insert y (delete x s)

ceiling _ empty = Nothing
ceiling x (insert y s) =
  case (ceiling x s) of
    Nothing -> if y >= x then Just y else Nothing
    (Just m) -> if y >= x && y < m then Just y else Just m
-}

-- Ejercicio 2
data Tree a = Leaf a | Node Int (Tree a) (Tree a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

size :: Tree a -> Int
size (Leaf _) = 1
size (Node t _ _) = t

t :: Tree Int
t =
  Node
    5
    (Node 2 (Leaf 7) (Leaf 1))
    (Node 3 (Leaf 5) (Node 2 (Leaf 7) (Leaf 2)))

t' :: Tree Int
t' = Node 5 (Node 4 (Node 3 (Node 2 (Leaf 7) (Leaf 1)) (Leaf 5)) (Leaf 7)) (Leaf 2)

-- Inciso a
mapReduceIndex :: (Int -> a -> b) -> (b -> b -> b) -> Tree a -> b
mapReduceIndex f op t = auxMRI f op 0 t

auxMRI :: (Int -> a -> b) -> (b -> b -> b) -> Int -> Tree a -> b
auxMRI f _ i (Leaf x) = f i x
auxMRI f op i (Node t izq der) =
  let (res_izq, res_der) = auxMRI f op i izq ||| auxMRI f op (i + size izq) der
   in res_izq `op` res_der

{-
Suponiendo que la función f, el operador op, el operador ||| y la función size tienen costo constante, tenemos que:
W(0) = c0
W(h) = 2W(h - 1) + c1

S(0) = c0
S(h) = S(h - 1) + c2
-}

-- Inciso b
sumEven :: Tree Int -> Int
sumEven t = mapReduceIndex (\i v -> if even i then v else 0) (+) t