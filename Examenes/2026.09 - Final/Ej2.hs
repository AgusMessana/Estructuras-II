import Seq
import Prelude hiding (drop, filter, length, map, take)

dominante :: Int -> Seq Float -> Seq (Int, Float, Float)
dominante n s =
  let size = length s
      sum = scan (+) 0 s
      f = (\i -> if i + 1 < n then nth (fst sum) (i + 1) else (nth (fst sum) (i + 1)) - (nth (fst sum) (i + 1 - n)))
      sumPrev = append (singleton 0) (tabulate f (size - 1))
      g = (\i -> if i + 1 < n then nth sumPrev (i + 1) / fromIntegral (i + 1) else (nth sumPrev (i + 1)) / fromIntegral n)
      avgPrev = append (singleton 0) (tabulate g (size - 1))
      h = (\i -> (i, nth s i, nth avgPrev i))
      all = tabulate h size
      k = (\(_, valor, promedio) -> valor > promedio)
   in filter k all