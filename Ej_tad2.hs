-- Ejercicio 1
{-
tad MultiDic (K : Ordered Set, V : Set) where
import Bool, Conjunto
  empty   : MultiDic K V
  insert  : K → V → MultiDic K V → MultiDic K V   -- agrega un valor al conjunto de valores de una clave
  erase   : K → V → MultiDic K V → MultiDic K V   -- elimina un par (clave, valor)
  lookup  : K → MultiDic K V → Conjunto V         -- devuelve el conjunto de valores asociado a una clave
  isValue : K → V → MultiDic K V → Bool           -- determina si un valor está asociado a una clave
  toMap   : MultiDic K V → Conjunto (K, V)        -- construye el conjunto de (clave, valor) que forman un multidiccionario

Constructores: empty / insert

erase _ _ empty = empty
erase k v (insert k' v' md) = if k == k' && v == v' then erase k v md else insert k' v' (erase k v md)

lookup _ empty = vacio
lookup k (insert k' v md) = if k == k' then agregar v (lookup k md) else lookup k md

isValue _ _ empty = False
isValue k v (insert k' v' md) = if k == k' && v == v' then True else isValue k v md

toMap empty = vacio
toMap (insert k v md) = agregar (k, v) (toMap md)
-}

-- Inciso b
data MultiDic k v = E | N (MultiDic k v) (k, Tree v) (MultiDic k v) deriving (Show)

data Tree a = Empty | Leaf a | Node Int (Tree a) (Tree a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

size :: Tree a -> Int
size Empty = 0
size (Leaf _) = 1
size (Node t _ _) = t

-- i
isValue :: (Ord k, Eq v) => k -> v -> MultiDic k v -> Bool
isValue _ _ E = False
isValue k v (N izq (k', tv) der)
  | k == k' = esta v tv
  | k < k' = isValue k v izq
  | otherwise = isValue k v der

esta :: (Eq v) => v -> Tree v -> Bool
esta _ Empty = False
esta x (Leaf y) = x == y
esta x (Node _ izq der) =
  let (esta_izq, esta_der) = esta x izq ||| esta x der
   in esta_izq || esta_der

-- ii
toMap :: (Ord k) => MultiDic k v -> Tree (k, Int, v)
toMap md = toMapAux md 0

toMapAux :: (Ord k) => MultiDic k v -> Int -> Tree (k, Int, v)
toMapAux E _ = Empty
toMapAux (N izq (k, tv) der) i =
  let raiz = crearTree k i tv
      (izq', der') = toMapAux izq i ||| toMapAux der i
   in juntar izq' (juntar raiz der')

juntar :: Tree a -> Tree a -> Tree a
juntar Empty t = t
juntar t Empty = t
juntar t1 t2 = Node (size t1 + size t2) t1 t2

crearTree :: (Ord k) => k -> Int -> Tree v -> Tree (k, Int, v)
crearTree _ _ Empty = Empty
crearTree k i (Leaf x) = Leaf (k, i, x)
crearTree k i (Node t izq der) =
  let (izq', der') = crearTree k i izq ||| crearTree k (i + size izq) der
   in Node t izq' der'

-- Inciso c
{-
erase :: (Ord k, Eq v) => k -> v -> MultiDic k v -> MultiDic k v
erase k v (N l (k', vs) r) | k == k' = N l (k, elim v vs) r
                           | k < k'  = N (erase k v l) (k', vs) r
                           | k > k'  = N l (k', vs) (erase k v r)
erase k v E = E

donde la función elim elimina un elemento de un árbol.

Probar por inducción estructural sobre t la siguiente propiedad: Si t es un bst, erase k v t es un bst, para cualesquiera k y v.

Hacemos inducción estructual sobte t:
* t = E
Si t = E, por definición de erase, erase k v E = E. Como E no tiene claves, trivialmente cumple la definición de BST. Luego, erase k v t es un BST. //

* t = N l (k', vs) r
HI: si l es BST, erase k v l es BST, y si r es BST, erase k v r es BST, para cualesquiera k y v.
Por definición de erase, tenemos tres subcasos. Si en erase k v t:
  * k == k'
    erase k v t = N l (k, elim v vs) r
    Tenemos que:
      * Por hipótesis, t es BST, así que l y r son BST. Como por definición de erase l y r se mantienen igual, siguen siendo BST.
      * Como k == k', reemplazar k' por k no altera el orden de las claves: las calves de la izquieda siguen siendo menores que k y las de la derecha mayores.
    Por lo tanto, erase k v t es BST. //
  * k < k'
    erase k v t = N (erase k v l) (k', vs) r
    Tenemos que:
      * Por hipótesis, t es BST, así que l y r son BST. Como por la definición de erase r se mantiene igual, r sigue siendo BST.
      * Por HI, sabiendo que l es BST, tenemos que erase k v l es BST.
      * erase nunca agrega ni cambia claves: solo modifica el Tree de valores de un nodo (en el caso k == k' reemplaza k' por k, que son iguales). Entonces las claves de erase k v l son las mismas que las de l. Como todas las claves de l eran menores que k', las de erase k v l también. Y como r se mantiene igual, las claves de r siguen siendo mayores a k'.
    Por lo tanto, erase k v t es BST. //
  * k > k'
    Análogo a k < k'.
    Por lo tanto, erase k v t es BST. //

Por principio de inducción estructural sobre t, la propiedad vale.
-}