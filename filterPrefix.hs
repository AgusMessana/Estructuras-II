data Tree a = E | N Int (Tree a) a (Tree a) deriving (Show)

size :: Tree a -> Int
size E = 0
size (N t _ _ _) = t

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

filterPrefix :: (a -> Bool) -> Tree a -> Tree a
filterPrefix _ E = E
filterPrefix p (N t izq x der)
  | size izq' < size izq = izq'
  | p x = N (size izq + 1 + size der') izq x der'
  | otherwise = izq
  where
    (izq', der') = filterPrefix p izq ||| filterPrefix p der
