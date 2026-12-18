import Seq
import Prelude hiding (drop, filter, length, map, take)

-- Inciso a
diasRecord :: Seq Int -> Int
diasRecord s =
  let n = length s
      (maxs, _) = scan max minBound s
      recordDays = tabulate (\i -> if nth s i > nth maxs i then 1 else 0) n
   in reduce (+) 0 recordDays

-- Inciso b
amplitud :: Seq (String, String, Int) -> Seq (String, Int)
amplitud s =
  let sinFecha = map (\(c, _, t) -> (c, t)) s
      ciuYTemp = collect sinFecha
   in map (\(ciu, temps) -> (ciu, reduce max minBound temps - reduce min maxBound temps)) ciuYTemp