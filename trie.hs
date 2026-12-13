data Trie = E | N String [Trie] deriving (Show)

-- ===== árboles de prueba =====
hoja :: String -> Trie
hoja s = N s []

-- el trie del enunciado: cumple todo
t :: Trie
t =
  N
    ""
    [ N "a" [N "al" [hoja "ala", hoja "alla"], hoja "asi"],
      N "b" [hoja "bis"],
      N "c" [hoja "con", hoja "ce"]
    ]

-- rompe inv2 en lo profundo: "ble" no tiene a "al" como prefijo
malo2 :: Trie
malo2 = N "" [N "a" [N "al" [hoja "ala", hoja "ble"]], hoja "b"]

-- rompe inv2 en la raíz: "x" no tiene a "a" como prefijo
malo2b :: Trie
malo2b = N "a" [hoja "x"]

-- rompe inv3 en lo profundo: "co" es prefijo de su hermano "con"
malo3 :: Trie
malo3 = N "" [N "a" [], N "c" [hoja "co", hoja "con"]]

-- rompe inv3: dos hermanos iguales (cada uno es prefijo del otro)
malo3b :: Trie
malo3b = N "" [hoja "a", hoja "a"]

-- rompe inv3 con el prefijo en el segundo hermano: "b" es prefijo de "bis"
malo3c :: Trie
malo3c = N "" [hoja "bis", hoja "b"]

-- con un E entre los hijos: cumple todo
conE :: Trie
conE = N "" [E, N "a" [E, hoja "al"]]

-- Inciso a
isPrefix :: String -> String -> Bool
isPrefix "" _ = True
isPrefix _ "" = False
isPrefix (x : xs) (y : ys) = x == y && isPrefix xs ys

-- Inciso b
esPrefijoDe :: String -> Trie -> Bool
esPrefijoDe _ E = True
esPrefijoDe s (N r _) = isPrefix s r

inv2 :: Trie -> Bool
inv2 E = True
inv2 (N r hijos) = and (map (esPrefijoDe r) hijos) && and (map inv2 hijos)

-- Inciso c
raices :: [Trie] -> [String]
raices [] = []
raices (E : ts) = raices ts
raices (N s _ : ts) = s : raices ts

hermanosOk :: [String] -> Bool
hermanosOk [] = True
hermanosOk (h : hs) = and (map (\x -> not (isPrefix h x) && not (isPrefix x h)) hs) && hermanosOk hs

inv3 :: Trie -> Bool
inv3 E = True
inv3 (N r hijos) = hermanosOk (raices hijos) && and (map inv3 hijos)

-- Inciso d
isTrie :: Trie -> Bool
isTrie E = False -- No tiene raíz, por lo que el primer invariante no vale.
isTrie t1@(N r _) = r == "" && inv2 t1 && inv3 t1

-- Inciso e
todas :: Trie -> [String]
todas E = []
todas (N r hijos) = r : concat (map todas hijos)

prefixes :: String -> Trie -> [String]
prefixes _ E = []
prefixes s t@(N r hijos)
  | isPrefix s r = todas t
  | isPrefix r s = concat (map (prefixes s) hijos)
  | otherwise = []