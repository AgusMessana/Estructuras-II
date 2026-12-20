data Tree a = E | N (Tree a) a (Tree a)

-- Inciso a
balanceado :: Tree a -> Bool
balanceado t = fst (aux t)

(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

aux :: Tree a -> (Bool, Int)
aux E = (True, 0)
aux (N izq x der) =
  let ((bal_izq, alt_izq), (bal_der, alt_der)) = aux izq ||| aux der
      bal_alt = abs (alt_izq - alt_der)
   in (bal_izq && bal_der && bal_alt <= 1, (max alt_izq alt_der) + 1)

-- Inciso b
rango :: (Ord a) => a -> a -> Tree a -> [a]
rango _ _ E = []
rango lo hi (N izq x der)
  | hi < x = rango lo hi izq
  | hi == x = rango lo hi izq ++ [x]
  | otherwise =
      if lo > x
        then rango lo hi der
        else rango lo hi izq ++ [x] ++ rango lo hi der