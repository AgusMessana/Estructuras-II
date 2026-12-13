-- Inciso a
{-
TAD Dict (K : Ordered Set, V : Set) where
import Nat, Bool, Maybe
  empty  : Dict K V
  size   : Dict K V → Nat
  insert : K → V → Dict K V → Dict K V   -- agrega un par (clave, valor) al diccionario (*)
  erase  : K → Dict K V → Dict K V       -- elimina del diccionario la información de una clave
  isKey  : K → Dict K V → Bool           -- determina si una clave pertenece al diccionario
  lookup : K → Dict K V → Maybe V        -- devuelve el valor asociado a una clave
  (*) Si la clave ya existe en el diccionario, se sobreescribe el valor antiguo.

Constructores: empty / insert

isKey _ empty = false
isKey k (insert k' v d) = if k == k' then true else isKey k d
size empty = 0
size (insert k v d) = if isKey k d then size d else 1 + size d
erase _ empty = empty
erase k (insert k' v d) = if k == k' then erase k d else insert k' v (erase k d)
lookup _ empty = Nothing
lookup k (insert k' v d) = if k == k' then Just v else lookup k d
-}

-- Inciso b
data BST k v = E | N (BST k v) (k, v) (BST k v) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

-- claves 2, 5, 8, 10, 15
d :: BST Int String
d =
  N
    (N (N E (2, "b") E) (5, "e") (N E (8, "h") E))
    (10, "j")
    (N E (15, "o") E)

toListD :: BST k v -> [(k, v)]
toListD E = []
toListD (N l p r) = toListD l ++ [p] ++ toListD r

isKeyD :: (Ord k) => k -> BST k v -> Bool
isKeyD _ E = False
isKeyD k (N izq (k', _) der)
  | k == k' = True
  | k < k' = isKeyD k izq
  | otherwise = isKeyD k der

insertD :: (Ord k) => k -> v -> BST k v -> BST k v
insertD k v E = N E (k, v) E
insertD k v (N izq (k', v') der)
  | k == k' = N izq (k, v) der
  | k < k' = N (insertD k v izq) (k', v') der
  | otherwise = N izq (k', v') (insertD k v der)

eraseD :: (Ord k) => k -> BST k v -> BST k v
eraseD _ E = E
eraseD k (N izq (k', v') der)
  | k == k' = case (izq, der) of
      (E, _) -> der
      (_, E) -> izq
      _ ->
        let (p, der') = eraseDAux der
         in N izq p der'
  | k < k' = N (eraseD k izq) (k', v') der
  | otherwise = N izq (k', v') (eraseD k der)

eraseDAux :: BST k v -> ((k, v), BST k v)
eraseDAux (N E (k, v) der) = ((k, v), der)
eraseDAux (N izq (k, v) der) =
  let (p, izq') = eraseDAux izq
   in (p, N izq' (k, v) der)

-- Inciso c
splitPred :: (Ord k) => BST k v -> (k -> Bool) -> (BST k v, BST k v)
splitPred E f = (E, E)
splitPred (N izq (k, v) der) f
  | f k = (N izq_si (k, v) der_si, joinD izq_no der_no)
  | otherwise = (joinD izq_si der_si, N izq_no (k, v) der_no)
  where
    ((izq_si, izq_no), (der_si, der_no)) = splitPred izq f ||| splitPred der f

joinD :: BST k v -> BST k v -> BST k v
joinD d E = d
joinD E d = d
joinD t1 t2 =
  let (p, t2') = eraseDAux t2
   in N t1 p t2'