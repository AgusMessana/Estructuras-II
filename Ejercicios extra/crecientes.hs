import Seq
import Prelude hiding (drop, filter, length, map, take)

base :: Int -> (Int, Int, Int, Int)
base v = (1, v, v, 1)

combine :: (Int, Int, Int, Int) -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
combine (s1, p1, u1, t1) (s2, p2, u2, t2) = (s, p, u, t)
  where
    s = if s2 == t2 && u1 < p2 then s2 + s1 else s2
    p = p1
    u = u2
    t = t1 + t2

crecientes :: Seq Int -> Int
crecientes s
  | length s == 0 = 0
  | otherwise =
      let baseS = map base s
          (prefs, tot) = scan combine (nth baseS 0) (drop baseS 1)
          total = append prefs (singleton tot)
          sufs = map (\(suf, _, _, _) -> suf) total
       in reduce max minBound sufs