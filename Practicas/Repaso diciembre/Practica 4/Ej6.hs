import Data.Sequence (Seq (Empty))

type Rank = Int

data Heap a = E | N Rank a (Heap a) (Heap a) deriving (Show)

rank :: Heap a -> Rank
rank E = 0
rank (N r _ _ _) = r

makeH :: a -> Heap a -> Heap a -> Heap a
makeH x a b =
  if rank a >= rank b
    then N (rank b + 1) x a b
    else N (rank a + 1) x b a

mergeL :: (Ord a) => Heap a -> Heap a -> Heap a
mergeL h1 E = h1
mergeL E h2 = h2
mergeL h1@(N _ x a1 b1) h2@(N _ y a2 b2) =
  if x <= y
    then makeH x a1 (mergeL b1 h2)
    else makeH y a2 (mergeL h1 b2)

fromList :: (Ord a) => [a] -> Heap a
fromList [] = E
fromList (x : xs) = mergeL (N 1 x E E) (fromList xs)

--------------------------------------------------------------------------------
fromList' :: (Ord a) => [a] -> Heap a
fromList' xs = mergePar (map crearHeap xs)

crearHeap :: a -> Heap a
crearHeap x = N 1 x E E

mergePar :: (Ord a) => [Heap a] -> Heap a
mergePar [] = E
mergePar [h] = h
mergePar hs = mergePar (ronda hs)

ronda :: (Ord a) => [Heap a] -> [Heap a]
ronda [] = []
ronda [h] = [h]
ronda (x : y : zs) = (mergeL x y) : (ronda zs)