import Seq
import Prelude hiding (drop, filter, length, map, take)

-- Inciso a
type Tupla6 = (Int, Int, Int, Int, Int, Int)

combine :: Tupla6 -> Tupla6 -> Tupla6
combine (m1, p1, s1, t1, pr1, u1) (m2, p2, s2, t2, pr2, u2) = (m, p, s, t, pr, u)
  where
    t = t1 + t2
    pr = pr1
    u = u2
    p = if p1 == t1 && u1 < pr2 then p1 + p2 else p1
    s = if s2 == t2 && u1 < pr2 then s2 + s1 else s2
    m = if u1 < pr2 then max m1 (max m2 (s1 + p2)) else max m1 m2

base :: Int -> Tupla6
base x = (1, 1, 1, 1, x, x)

sccml :: Seq Int -> Int
sccml s
  | length s == 0 = 0
  | otherwise =
      let mappedS = map base s
          (m, _, _, _, _, _) = reduce combine (nth mappedS 0) (drop mappedS 1)
       in m - 1

-- Inciso b
type Tupla4 = (Int, Int, Int, Int)

combine' :: Tupla4 -> Tupla4 -> Tupla4
combine' (s1, t1, pr1, u1) (s2, t2, pr2, u2) = (s, t, pr, u)
  where
    pr = pr1
    u = u2
    t = t1 + t2
    s = if s2 == t2 && u1 < pr2 then s2 + s1 else s2

base' :: Int -> Tupla4
base' x = (1, 1, x, x)

sccml' :: Seq Int -> Int
sccml' s
  | length s == 0 = 0
  | otherwise =
      let mappedS = map base' s
          (prefs, total) = scan combine' (nth mappedS 0) (drop mappedS 1)
          tot = append prefs (singleton total)
          sufs = map (\(su, _, _, _) -> su) tot
       in (reduce max 0 sufs) - 1