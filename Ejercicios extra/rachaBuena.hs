import Seq
import Prelude hiding (drop, filter, length, map, take)

rachaBuena :: Seq Float -> Int
rachaBuena s =
  let n         = length s
      (pref, _) = scan (+) 0 s
      f         = (\i -> if i == 0 then True else (nth s i) > ((nth pref i) / fromIntegral i))
      buenos    = tabulate f n          -- Seq Bool
      g         = base
      h         = combine
      (sufs, t) = scan h (0, 0) (map g buenos)
      k         = fst
   in reduce max 0 (map k (append sufs (singleton t)))

combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
combine (s1, t1) (s2, t2) = (s, t)
  where
    s = if s2 == t2 then s1 + s2 else s2
    t = t1 + t2

base :: Bool -> (Int, Int)
base b = if b then (1, 1) else (0, 1)