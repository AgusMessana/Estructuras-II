import Seq
import Prelude hiding (drop, filter, length, map, take)

rev :: Seq a -> Seq a
rev s = let n = length s in tabulate (\i -> nth s (n - 1 - i)) n

lideres :: Seq Int -> Seq (Int, Int)
lideres s =
  let n = length s
      rs = rev s
      b = 0
      (mr, _) = scan max b rs
      maxDer = rev mr
      f = (\i -> (i, nth s i - nth maxDer i))
      info = tabulate f n
      h = (\(_, val) -> val > 0)
   in filter h info