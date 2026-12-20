data Tree a = E | N (Tree a) a (Tree a)

t :: Tree Int
t = N (N (N E 1 E) 3 (N E 4 E)) 5 (N E 8 (N E 9 E))

-- Inciso a
(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

nivel :: Int -> Tree a -> [a]
nivel _ E = []
nivel n (N izq x der)
  | n == 0 = [x]
  | otherwise =
      let (elems_izq, elems_der) = nivel (n - 1) izq ||| nivel (n - 1) der
       in elems_izq ++ elems_der

-- Inciso b
sucesor :: (Ord a) => a -> Tree a -> Maybe a
sucesor _ E = Nothing
sucesor v (N izq x der)
  | v >= x = sucesor v der
  | otherwise = case sucesor v izq of
      Nothing -> Just x
      (Just m) -> Just m