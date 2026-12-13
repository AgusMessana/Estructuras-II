import Seq
import Prelude hiding (drop, filter, length, map, take)

recordVentanas :: Int -> Seq Int -> Seq Int
recordVentanas k s =
  let n = length s
      (pref, tot) = scan (+) 0 s
      acum = append (drop pref 1) (singleton tot)
      f = (\i -> if i < k then nth acum i else nth acum i - nth acum (i - k))
      ventana = tabulate f n
      b = minBound
      (maxPrev, _) = scan max b ventana
      g = (\i -> (i, nth ventana i))
      marcados = tabulate g n
      h = (\(ind, val) -> val > nth maxPrev ind)
   in map fst (filter h marcados)