import Seq
import Prelude hiding (drop, filter, length, map, take)

posMaximo :: Seq Int -> Int
posMaximo s =
  let sIndex = tabulate (\i -> (nth s i, i)) (length s)
      parMax = reduce maxIndex (minBound, maxBound) sIndex
   in snd parMax

maxIndex :: (Int, Int) -> (Int, Int) -> (Int, Int)
maxIndex (v1, i1) (v2, i2)
  | v1 == v2 = if i1 < i2 then (v1, i1) else (v2, i2)
  | v1 > v2 = (v1, i1)
  | otherwise = (v2, i2)

records :: Seq Int -> Int
records s =
  let (maxParciales, _) = scan max minBound s
      maxs = tabulate (\i -> if (nth s i) > (nth maxParciales i) then 1 else 0) (length maxParciales)
   in reduce (+) 0 maxs