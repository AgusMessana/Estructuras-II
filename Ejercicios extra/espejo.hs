data Tree a = E | N (Tree a) a (Tree a)

inorder :: Tree a -> [a]
inorder E = []
inorder (N l x r) = inorder l ++ [x] ++ inorder r

-- Inciso a
(|||) :: a -> b -> (a, b)
a ||| b = (a, b)

espejo :: Tree a -> Tree a
espejo E = E
espejo (N izq x der) =
  let (izq', der') = espejo izq ||| espejo der
   in N der' x izq'

-- Inciso b
{-
Probá por inducción estructural que, para todo árbol t:

inorder (espejo t) = reverse (inorder t), donde:

reverse []       = []
reverse (x : xs) = reverse xs ++ [x]

Hacemos inducción estructural sobre t
* Caso base: t = E
  inorder (espejo E)
  = {espejo. 1}
  inorder E
  = {inorder. 1}
  []
  = {reverse. 1}
  reverse []
  = {inorder. 1}
  reverse (inorder E). //

* Paso inductivo: t = (N izq x der)
  Tenemos dos HI's:
  1. inorder (espejo izq) = reverse (inorder izq)
  2. inorder (espejo der) = reverse (inorder der)

  inorder (espejo (N izq x der))
  = {espejo. 2}
  let (izq', der') = espejo izq ||| espejo der
   in inorder (N der' x izq')
  = {def. let}
  inorder (N (espejo der) x (espejo izq))
  = {inorder. 2}
  inorder (espejo der) ++ [x] ++ inorder (espejo izq)
  = {HI. 1, 2}
  reverse (inorder der) ++ [x] ++ reverse (inorder izq)
  = {Lema 1: reverse [x] = [x]}
  reverse (inorder der) ++ (reverse [x] ++ reverse (inorder izq))
  = {Lema 2: reverse (xs ++ ys) = reverse ys ++ reverse xs}
  reverse (inorder der) ++ reverse (inorder izq ++ [x])
  = {Lema 2}
  reverse ((inorder izq ++ [x]) ++ inorder der)
  = {Lema 3: asociatividad de ++}
  reverse (inorder izq ++ ([x] ++ inorder der))
  = {inorder. 2}
  reverse (inorder (N izq x der)). //

Luego, por principio de inducción estructural, la propiedad vale. //
-}