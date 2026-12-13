{-
tad List (A : Ordered Set) where
import Bool
  nil        : List A                    -- construye una lista vacía
  cons       : A → List A → List A       -- agrega un elemento a la lista
  elem       : A → List A → Bool         -- determina si un elemento está en la lista
  remove     : A → List A → List A       -- elimina la ocurrencia de un elemento en la lista
  removeDups : List A → List A           -- remueve los elementos duplicados en una lista
  sort       : List A → List A           -- ordena los elementos de una lista
-}

-- Inciso a
{-
Constructores: nil / cons
elem _ nil = False
elem x (cons y ys) = if x == y then True else elem x ys

remove _ nil = nil
remove y (cons x xs) = if y == x then xs else cons x (remove y xs)

removeDups nil = nil
removeDups (cons x xs) = if elem x xs then removeDups xs else cons x (removeDups xs)

sort nil = nil
sort (cons x xs) = insertOrd x (sort xs)

insertOrd : A -> List A -> List A
insertOrd x nil = cons x nil
insertOrd x (cons y ys) = if x > y then cons y (insertOrd x ys) else cons x (cons y ys)
-}