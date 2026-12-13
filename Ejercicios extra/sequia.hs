import Seq
import Prelude hiding (drop, filter, length, map, take)

sequia :: Seq Float -> Int
sequia s =
  let base x = if x == 0 then (1, 1, 1, 1) else (0, 0, 0, 1)
      e = (0, 0, 0, 0)
      combine (m1, p1, s1, t1) (m2, p2, s2, t2) = (m, p, suf, t)
        where
          m = max m1 (max m2 (s1 + p2))
          p = if p1 == t1 then p1 + p2 else p1
          suf = if s2 == t2 then s1 + s2 else s2
          t = t1 + t2
      (res, _, _, _) = reduce combine e (map base s)
   in res