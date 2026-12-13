import Seq
import Prelude hiding (drop, filter, length, map, take)

combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
combine (s1, t1) (s2, t2) = (s, t)
  where
    t = t1 + t2
    s = if s2 == t2 then s1 + s2 else s2

base :: Float -> Float -> (Int, Int)
base val x
  | x <= val = (0, 1)
  | otherwise = (1, 1)

longestStreak :: Float -> Seq Float -> Int
longestStreak val s =
  let mappedS = map (base val) s
      (scanedS, tot) = scan combine (0, 0) mappedS
      totalS = append (drop scanedS 1) (singleton tot)
      sufixes = map fst totalS
   in reduce max 0 sufixes