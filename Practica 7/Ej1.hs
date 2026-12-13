import Seq
import Prelude hiding (drop, filter, length, map, take)

-- Inciso a
promedios :: Seq Int -> Seq Float
promedios s
  | length s == 0 = emptyS
  | otherwise =
      let (suma, fin) = scan (+) 0 s
          sumTot = append (drop suma 1) (singleton fin)
       in tabulate (\i -> fromIntegral (nth sumTot i) / fromIntegral (i + 1)) (length sumTot)

-- Inciso b
mayores :: Seq Int -> Int
mayores s
  | length s == 0 = 0
  | otherwise =
      let (maxParciales, _) = scan max minBound s
          maxs = tabulate (\i -> if (nth s i) > (nth maxParciales i) then 1 else 0) (length maxParciales)
       in (reduce (+) 0 maxs) - 1