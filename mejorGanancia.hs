import Seq
import Prelude hiding (drop, filter, length, map, take, reverse)

mejorGanancia :: Seq Int -> Int
mejorGanancia s =
  let n = length s
      mejorVenta = reverse (fst (scan op b (reverse s)))
      diff = tabulate (\i -> nth mejorVenta i - nth s i) (n - 1)
   in if n < 2 then 0 else reduce max 0 diff

op :: Int -> Int -> Int
op = max

b :: Int
b = minBound

reverse :: Seq a -> Seq a
reverse s =
  let n = length s
   in tabulate (\i -> nth s (n - i - 1)) n