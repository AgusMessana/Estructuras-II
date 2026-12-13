import Seq
import Prelude hiding (drop, filter, length, map, take)

combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
combine (s1, t1) (s2, t2) = (s, t)
  where
    s = if s2 == t2 then s1 + s2 else s2
    t = t1 + t2

base :: Float -> (Float, Float) -> (Int, Int)
base p (max_t, min_t)
  | (max max_t min_t) <= p = (1, 1)
  | otherwise = (0, 1)

coldWaveDays :: Seq (Float, Float) -> Float -> Int
coldWaveDays s p =
  let mappedS = map (base p) s
      (scanedS, tot) = scan combine (0, 0) mappedS
      scanedSTot = append scanedS (singleton tot)
      sufixes = map fst scanedSTot
      maxSuf = reduce max 0 sufixes
   in if maxSuf < 3 then 0 else maxSuf