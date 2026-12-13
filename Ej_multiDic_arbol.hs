-- Inciso a
{-
TAD MultiDic (K : Ordered Set, V : Set) where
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
isValue k v empty = False
isValue k v (insert k' v' md) = if k == k' && v == v' then True else isValue k v md
toMap empty = vacio
toMap (insert k v md) = agregar (k, v) (toMap md)
-}

-- Iniso b
data MultiDic k v = EM | NM (MultiDic k v) (k, TreeM v) (MultiDic k v) deriving (Show)

data TreeM a = EmptyM | LeafM a | NodeM Int (TreeM a) (TreeM a) deriving (Show)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

sizeM :: TreeM a -> Int
sizeM EmptyM = 0
sizeM (LeafM _) = 1
sizeM (NodeM t _ _) = t

md :: MultiDic Int Char
md =
  NM
    EM
    (1, NodeM 3 (NodeM 2 (LeafM 'a') (LeafM 'f')) (LeafM 'g'))
    (NM EM (2, NodeM 2 (LeafM 'm') (LeafM 'a')) EM)

toListM :: TreeM a -> [a]
toListM EmptyM = []
toListM (LeafM x) = [x]
toListM (NodeM _ l r) = toListM l ++ toListM r

isValue :: (Ord k, Eq v) => k -> v -> MultiDic k v -> Bool
isValue _ _ EM = False
isValue k v (NM izq (k', tv) der)
  | k == k' = buscar v tv
  | k < k' = isValue k v izq
  | otherwise = isValue k v der

buscar :: (Eq v) => v -> TreeM v -> Bool
buscar _ EmptyM = False
buscar v (LeafM v') = v == v'
buscar v (NodeM _ izq der) =
  let (is_izq, is_der) = buscar v izq ||| buscar v der
   in is_izq || is_der

toMap :: (Ord k) => MultiDic k v -> TreeM (k, Int, v)
toMap EM = EmptyM
toMap (NM izq (k, tv) der) =
  let tvr = indexTree k 0 tv
      (izq', der') = toMap izq ||| toMap der
   in joinM izq' (joinM tvr der')

indexTree :: k -> Int -> TreeM v -> TreeM (k, Int, v)
indexTree _ _ EmptyM = EmptyM
indexTree k n (LeafM x) = LeafM (k, n, x)
indexTree k n (NodeM t izq der) =
  let (izq', der') = indexTree k n izq ||| indexTree k (n + sizeM izq) der
   in NodeM t izq' der'

joinM :: TreeM a -> TreeM a -> TreeM a
joinM EmptyM t = t
joinM t EmptyM = t
joinM t1 t2 = NodeM (sizeM t1 + sizeM t2) t1 t2