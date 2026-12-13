import Seq
import Prelude hiding (drop, filter, length, map, take)

cantMultiplos :: Seq Int -> Int
cantMultiplos s =
  let dividen = tabulate (\i -> length (filter (\y -> mod (nth s i) y == 0) (drop s (i + 1)))) (length s)
   in reduce (+) 0 dividen