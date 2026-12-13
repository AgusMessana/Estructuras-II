import Seq
import Prelude hiding (drop, filter, length, map, take)

highestIndexes :: Seq Float -> Seq Int
highestIndexes s =
  let n = length s
      (sumaAnt, _) = scan (+) 0 s
      promsYIndex = tabulate (\i -> if i == 0 then (0, i) else ((nth sumaAnt i) / fromIntegral i, i)) n
      filteredS = filter (\(prom, index) -> nth s index > prom) promsYIndex
   in map snd filteredS