import Seq
import Prelude hiding (drop, filter, length, map, take)

spaml :: Seq Int -> Int
spaml s
  | n <= 2 = n
  | otherwise = spaml_aux s
  where
    n = length s

spaml_aux :: Seq Int -> Int
spaml_aux s =
  let n = length s
      s_dif = tabulate (\i -> nth s (i + 1) - nth s i) (n - 1)
      s_info = map f s_dif
      (s_red, r) = scan g (nth s_info 0) (drop s_info 1)
      s_res = map h (append s_red (singleton r))
      f = \d -> (1, 1, d, d)
      g = combine
      h = (\(suf, _, _, _) -> suf)
   in 1 + reduce max 0 s_res

combine :: (Int, Int, Int, Int) -> (Int, Int, Int, Int) -> (Int, Int, Int, Int)
combine (s1, t1, pr1, u1) (s2, t2, pr2, u2) = (s, t, pr, u)
  where
    t = t1 + t2
    pr = pr1
    u = u2
    s = if s2 == t2 && u1 == pr2 then s1 + s2 else s2