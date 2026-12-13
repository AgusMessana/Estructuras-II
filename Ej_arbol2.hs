data GTree a = Node a [GTree a] deriving (Show)

hoja :: a -> GTree a
hoja x = Node x []

t1 :: GTree Int
t1 = Node 1 [Node 2 [hoja 5], Node 3 [Node 6 [hoja 7]], hoja 4]

t2 :: GTree Int
t2 = Node 8 [hoja 3, Node 9 [Node 3 [hoja 5]]]

-- Inciso a
elemT :: (Eq a) => a -> GTree a -> Bool
elemT x (Node y hijos) = x == y || or (map (elemT x) hijos)

-- Inciso b
descendent :: (Eq a) => a -> a -> GTree a -> Bool
descendent x y (Node z hijos) =
  (z == x && or (map (elemT y) hijos))
    || or (map (descendent x y) hijos)