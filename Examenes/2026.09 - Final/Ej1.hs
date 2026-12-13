{-
tad OrderedSet (A : Ordered Set) where
import Maybe, Bool
  empty   : OrderedSet A                                    -- construye un conjunto vacío
  insert  : A → OrderedSet A → OrderedSet A                 -- agrega un elemento al conjunto ordenado
  join    : OrderedSet A → OrderedSet A → OrderedSet A      -- une dos conjuntos ordenados
  *minimum : OrderedSet A → Maybe A                          -- devuelve el menor elemento del conjunto ordenado
  delMin  : OrderedSet A → OrderedSet A                     -- elimina el menor elemento del conjunto
  split   : A → OrderedSet A → (OrderedSet A, OrderedSet A) -- dado un elemento x y un conjunto s, construye dos conjuntos con los elementos de s menores o iguales a x y los elementos mayores a x
-}

-- Inciso a
{-
Constructores: empty | insert

minimum empty = Nothing
minimum (insert x s) =
  case minimum s of
    Nothing -> Just x
    Just m -> Just (min x m)
delMin empty = empty
delMin (insert x s) =
  case minimum s of
    Nothing -> empty
    (Just m)
      | x < m -> s
      | x == m -> delMin s
      | otherwise -> insert x (delMin s)
split _ empty = (empty, empty)
split x (insert y s) =
  let (l, r) = split x s
   in if y <= x then (insert y l, r) else (l, insert y r)
-}

-- Inciso b
data BST a = E | N (BST a) a (BST a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

delMin :: BST a -> BST a
delMin E = E
delMin t =
  let (_, resto) = minimoYResto t
   in resto

minimoYResto :: BST a -> (a, BST a)
minimoYResto E = error "Las hojas no tienen valores."
minimoYResto (N E x der) = (x, der)
minimoYResto (N izq x der) =
  let (minimo, izq') = minimoYResto izq
   in (minimo, N izq' x der)

split :: (Ord a) => a -> BST a -> (BST a, BST a)
split _ E = (E, E)
split x (N izq y der)
  | y <= x =
      let (der_min, der_max) = split x der
       in (N izq y der_min, der_max)
  | otherwise =
      let (izq_min, izq_max) = split x izq
       in (izq_min, N izq_max y der)

join :: (Ord a) => BST a -> BST a -> BST a
join E t = t
join t E = t
join (N izq x der) t2 =
  let (min_x, max_x) = split x t2
      (izq', der') = join izq (sinX x min_x) ||| join der max_x
   in (N izq' x der')

sinX :: (Ord a) => a -> BST a -> BST a
sinX _ E = E
sinX x t =
  let (maximo, resto) = maximoYResto t
   in if x == maximo then resto else t

maximoYResto :: BST a -> (a, BST a)
maximoYResto E = error "Las hojas no tienen valores."
maximoYResto (N izq x E) = (x, izq)
maximoYResto (N izq x der) =
  let (maximo, der') = maximoYResto der
   in (maximo, N izq x der')

-- Inciso c
{-
Suponiendo que los comparadores y constructores tienen costo constante, tenemos que:
W(0) = c0
W(h) = W(h - 1) + c1
-}