-- Inciso b
{-
tad Dict (K : Ordered Set, V : Set) where
import Bool, Maybe
  empty  : Dict K V
  insert : K → V → Dict K V → Dict K V    -- agrega un par (clave, valor) al diccionario (*)
  erase  : K → Dict K V → Dict K V        -- elimina del diccionario la información de una clave
  isKey  : K → Dict K V → Bool            -- determina si una clave pertenece al diccionario
  lookup : K → Dict K V → Maybe V         -- devuelve el valor asociado a una clave
-}

data BST k v = E | N (BST k v) (k, v) (BST k v)

{-
lookup k E = Nothing
lookup k (N l (q, v) r) | k == q    = Just v
                        | k < q     = lookup k l
                        | otherwise = lookup k r

insert k v E = N E (k, v) E
insert k v (N l (q, w) r) | k == q    = N l (k, v) r
                          | k < q     = N (insert k v l) (q, w) r
                          | otherwise = N l (q, w) (insert k v r)

Probar por inducción estructural sobre t la siguiente propiedad:
lookup k (insert k v t) = Just v

Hacemos inducción estructural sobre t:
\* Caso base: t = E
  lookup k (insert k v E)
  = {def. insert, E}
  lookup k (N E (k, v) E)
  = {def. lookup, k == k}
  Just v //
  Luego, el caso base vale.

\* Paso inductivo: t = (N l (q, w) r)
Por HI, tenemos:
  - lookup k (insert k v l) = Just v
  - lookup k (insert k v r) = Just v
Veamos los tres casos:
  - k == q
    lookup k (insert k v (N l (q, w) r))
    = {def. insert, k == q}
    lookup k (N l (k, v) r)
    = {def. lookup, k == k}
    Just v //
  - k < q
    lookup k (insert k v (N l (q, w) r))
    = {def. insert, k < q}
    lookup k (N (insert k v l) (q, w) r)
    = {def. lookup, k < q}
    lookup k (insert k v l)
    = {HI}
    Just v //
  - k > q
    lookup k (insert k v (N l (q, w) r))
    = {def. insert, otherwise}
    lookup k (N l (q, w) (insert k v r))
    = {def. lookup, otherwise}
    lookup k (insert k v r)
    = {HI}
    Just v //
  Como los tres casos valen, el paso inductivo vale.
Por principio de inducción estructural sobre t, la propiedad vale.
-}